package org.codehaus.mojo.versions;

/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements.  See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership.  The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied.  See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

import javax.inject.Inject;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.TreeSet;

import org.apache.maven.artifact.Artifact;
import org.apache.maven.model.Dependency;
import org.apache.maven.model.Extension;
import org.apache.maven.model.Plugin;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.apache.maven.plugins.annotations.ResolutionScope;
import org.apache.maven.project.MavenProject;
import org.codehaus.mojo.versions.api.IgnoreVersionHelper;
import org.codehaus.mojo.versions.api.recording.ChangeRecorder;
import org.codehaus.mojo.versions.model.IgnoreVersion;
import org.codehaus.mojo.versions.rewriting.MutableXMLStreamReader;
import org.codehaus.mojo.versions.rule.RuleService;
import org.codehaus.mojo.versions.rule.RulesServiceBuilder;
import org.codehaus.mojo.versions.utils.ArtifactFactory;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.spi.connector.transport.TransporterProvider;

/**
 * Displays the artifacts the project uses in a version that the version rules ignore.
 *
 * <p>The other goals apply the ignored versions of the rules (the {@code rulesUri} file, {@code ruleSet},
 * {@code ignoredVersions} and Dependabot ignores) only to the candidate versions of an update, and say nothing
 * when the version the project already uses is one of them. This goal checks those current versions instead,
 * for example after a released version has been found broken and added to the rules:</p>
 * <ul>
 *     <li>the resolved dependencies of the project, transitive ones included, with the path that brings each
 *     of them in,</li>
 *     <li>the parent projects,</li>
 *     <li>the build plugins and their dependencies, and the build extensions.</li>
 * </ul>
 * <p>Set {@link #failOnIgnoredVersions} to make the build fail when any is found.</p>
 *
 * @since 2.26.0
 */
@Mojo(name = "display-ignored-versions", threadSafe = true, requiresDependencyResolution = ResolutionScope.TEST)
public class DisplayIgnoredVersionsMojo extends AbstractVersionsDisplayMojo {

    /**
     * Whether to fail the build if the project uses any artifact in a version that the version rules ignore.
     *
     * @since 2.26.0
     */
    @Parameter(property = "versions.failOnIgnoredVersions", defaultValue = "false")
    protected boolean failOnIgnoredVersions;

    /**
     * Creates a new instance.
     *
     * @param artifactFactory     the artifact factory
     * @param repositorySystem    the repository system
     * @param transporterProvider the transporter provider used to fetch a remote {@code rulesUri}
     * @param changeRecorders     the change recorders
     * @throws MojoExecutionException when things go wrong
     */
    @Inject
    public DisplayIgnoredVersionsMojo(
            ArtifactFactory artifactFactory,
            RepositorySystem repositorySystem,
            TransporterProvider transporterProvider,
            Map<String, ChangeRecorder> changeRecorders)
            throws MojoExecutionException {
        super(artifactFactory, repositorySystem, transporterProvider, changeRecorders);
    }

    @Override
    protected boolean getAllowSnapshots() {
        return false;
    }

    @Override
    public void execute() throws MojoExecutionException, MojoFailureException {
        if (skip) {
            getLog().info("Skipping execution");
            return;
        }
        logInit();

        RuleService ruleService = new RulesServiceBuilder()
                .withMavenSession(session)
                .withTransporterProvider(transporterProvider)
                .withServerId(serverId)
                .withRulesUri(rulesUri)
                .withRuleSet(ruleSet)
                .withIgnoredVersions(ignoredVersions)
                .withDependabotConfig(dependabotConfig)
                .withDependabotTargetBranch(dependabotTargetBranch)
                .withLog(getLog())
                .build();

        List<String> found = findIgnoredVersions(ruleService);
        if (found.isEmpty()) {
            logLine(false, "The project uses no artifact in an ignored version.");
            return;
        }
        logLine(false, "The following artifacts are used in a version that the version rules ignore:");
        found.forEach(line -> logLine(false, "  " + line));
        if (failOnIgnoredVersions) {
            throw new MojoFailureException(
                    "The project uses " + found.size() + " artifact(s) in a version that the version rules ignore");
        }
    }

    private List<String> findIgnoredVersions(RuleService ruleService) {
        List<String> found = new ArrayList<>();

        for (MavenProject parent = getProject().getParent(); parent != null; parent = parent.getParent()) {
            check(ruleService, "parent", parent.getGroupId(), parent.getArtifactId(), parent.getVersion(), "")
                    .ifPresent(found::add);
        }

        // sorted for a stable output; getArtifacts() returns them in resolution order
        TreeSet<String> dependencies = new TreeSet<>();
        for (Artifact artifact : getProject().getArtifacts()) {
            check(
                            ruleService,
                            "dependency",
                            artifact.getGroupId(),
                            artifact.getArtifactId(),
                            artifact.getVersion(),
                            trail(artifact))
                    .ifPresent(dependencies::add);
        }
        found.addAll(dependencies);

        for (Plugin plugin : getProject().getBuildPlugins()) {
            check(ruleService, "plugin", plugin.getGroupId(), plugin.getArtifactId(), plugin.getVersion(), "")
                    .ifPresent(found::add);
            for (Dependency dependency : plugin.getDependencies()) {
                check(
                                ruleService,
                                "dependency",
                                dependency.getGroupId(),
                                dependency.getArtifactId(),
                                dependency.getVersion(),
                                " of plugin " + plugin.getKey())
                        .ifPresent(found::add);
            }
        }

        for (Extension extension : getProject().getBuildExtensions()) {
            check(
                            ruleService,
                            "extension",
                            extension.getGroupId(),
                            extension.getArtifactId(),
                            extension.getVersion(),
                            "")
                    .ifPresent(found::add);
        }
        return found;
    }

    /**
     * Returns the report line for the artifact if one of its ignored versions matches its version.
     */
    private static Optional<String> check(
            RuleService ruleService, String kind, String groupId, String artifactId, String version, String suffix) {
        if (groupId == null || artifactId == null || version == null) {
            return Optional.empty();
        }
        for (IgnoreVersion ignoreVersion : ruleService.getIgnoredVersions(groupId, artifactId)) {
            if (IgnoreVersionHelper.isVersionIgnored(version, ignoreVersion)) {
                return Optional.of(kind + " " + gav(groupId, artifactId, version) + suffix + " (ignored by "
                        + ignoreVersion + ")");
            }
        }
        return Optional.empty();
    }

    private static String gav(String groupId, String artifactId, String version) {
        return groupId + ":" + artifactId + ":" + version;
    }

    /**
     * The path that brings the artifact in, without the project itself and the artifact, e.g.
     * {@code " via g:a:1 -> g:b:2"}; empty for a direct dependency.
     */
    private static String trail(Artifact artifact) {
        List<String> trail = artifact.getDependencyTrail();
        if (trail == null || trail.size() <= 2) {
            return "";
        }
        return " via " + String.join(" -> ", trail.subList(1, trail.size() - 1));
    }

    @Override
    protected void update(MutableXMLStreamReader pom) {
        // not used
    }
}
