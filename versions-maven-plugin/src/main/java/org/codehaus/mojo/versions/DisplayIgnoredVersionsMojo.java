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

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.net.URL;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Enumeration;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.TreeSet;

import org.apache.maven.RepositoryUtils;
import org.apache.maven.artifact.Artifact;
import org.apache.maven.artifact.ArtifactUtils;
import org.apache.maven.execution.MavenSession;
import org.apache.maven.model.Dependency;
import org.apache.maven.model.Extension;
import org.apache.maven.model.Plugin;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.apache.maven.plugins.annotations.ResolutionScope;
import org.apache.maven.project.ExtensionDescriptorBuilder;
import org.apache.maven.project.MavenProject;
import org.codehaus.mojo.versions.api.IgnoreVersionHelper;
import org.codehaus.mojo.versions.api.recording.ChangeRecorder;
import org.codehaus.mojo.versions.model.IgnoreVersion;
import org.codehaus.mojo.versions.rewriting.MutableXMLStreamReader;
import org.codehaus.mojo.versions.rule.RuleService;
import org.codehaus.mojo.versions.rule.RulesServiceBuilder;
import org.codehaus.mojo.versions.utils.ArtifactFactory;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.RepositorySystemSession;
import org.eclipse.aether.artifact.ArtifactTypeRegistry;
import org.eclipse.aether.artifact.DefaultArtifact;
import org.eclipse.aether.collection.CollectRequest;
import org.eclipse.aether.collection.DependencyCollectionException;
import org.eclipse.aether.graph.DependencyFilter;
import org.eclipse.aether.graph.DependencyNode;
import org.eclipse.aether.repository.RemoteRepository;
import org.eclipse.aether.resolution.VersionRequest;
import org.eclipse.aether.resolution.VersionResolutionException;
import org.eclipse.aether.spi.connector.transport.TransporterProvider;
import org.eclipse.aether.util.artifact.JavaScopes;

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
 *     <li>the build plugins and the build extensions, with the dependencies they run with: those their own POMs
 *     bring in, transitive ones included, and those declared for the plugin in the project. The artifacts that
 *     Maven provides to every plugin itself, such as {@code maven-plugin-api} or {@code slf4j-api}, and those that
 *     the build extensions of the project export to the plugins, are not reported: a plugin does not run with
 *     the version its POM asks for, but with the one Maven or the extension supplies.</li>
 * </ul>
 * <p>Each artifact, plugin, extension and parent is checked in the version that has been resolved for it, also when
 * it is declared with a version range. A snapshot is checked in the build that the repository metadata selects, such
 * as {@code 1.0-20250101.120000-1}, and is ignored both by the rules for that build and by those for
 * {@code 1.0-SNAPSHOT}. A snapshot that the build takes from the reactor, or a parent read from the file system,
 * keeps its {@code -SNAPSHOT} version.</p>
 * <p>The rules apply to every classifier of an artifact; the report shows the classifier, if any, as
 * {@code groupId:artifactId:extension:classifier:version}.</p>
 * <p>The goal reads only POMs and repository metadata: it downloads no artifact file.</p>
 * <p>Set {@link #failOnIgnoredVersions} to make the build fail when any is found.</p>
 *
 * @since 2.27.0
 */
@Mojo(name = "display-ignored-versions", threadSafe = true, requiresDependencyCollection = ResolutionScope.TEST)
public class DisplayIgnoredVersionsMojo extends AbstractVersionsDisplayMojo {

    /**
     * Whether to fail the build if the project uses any artifact in a version that the version rules ignore.
     *
     * @since 2.27.0
     */
    @Parameter(property = "versions.failOnIgnoredVersions", defaultValue = "false")
    protected boolean failOnIgnoredVersions;

    /** The {@code groupId:artifactId} of the artifacts that Maven provides to the plugins and extensions. */
    private Set<String> coreExports;

    /** The {@code groupId:artifactId:version} of the projects of the reactor. */
    private Set<String> reactor;

    /** The version rules. */
    private RuleService ruleService;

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

        ruleService = new RulesServiceBuilder()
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

        coreExports = coreExports();
        reactor = new HashSet<>();
        for (MavenProject project : session.getProjects()) {
            reactor.add(ArtifactUtils.key(project.getGroupId(), project.getArtifactId(), project.getVersion()));
        }
        List<String> found = findIgnoredVersions();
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

    private List<String> findIgnoredVersions() throws MojoExecutionException {
        List<String> found = new ArrayList<>();

        for (MavenProject parent = getProject().getParent(); parent != null; parent = parent.getParent()) {
            check(ruleService, "parent", parent.getGroupId(), parent.getArtifactId(), parentVersion(parent))
                    .ifPresent(found::add);
        }

        // sorted for a stable output; getArtifacts() returns them in resolution order
        TreeSet<String> dependencies = new TreeSet<>();
        for (Artifact artifact : getProject().getArtifacts()) {
            checkDependency(
                            RepositoryUtils.toArtifact(artifact),
                            getProject().getRemoteProjectRepositories(),
                            trail(artifact))
                    .ifPresent(dependencies::add);
        }
        found.addAll(dependencies);

        for (Plugin plugin : getProject().getBuildPlugins()) {
            checkRuntime(
                    "plugin",
                    plugin.getGroupId(),
                    plugin.getArtifactId(),
                    plugin.getVersion(),
                    plugin.getDependencies(),
                    getProject().getExtensionDependencyFilter(),
                    found);
        }

        for (Extension extension : getProject().getBuildExtensions()) {
            checkRuntime(
                    "extension",
                    extension.getGroupId(),
                    extension.getArtifactId(),
                    extension.getVersion(),
                    Collections.emptyList(),
                    null,
                    found);
        }
        return found;
    }

    /**
     * The {@code groupId:artifactId} of the artifacts that Maven provides to the class realms of the plugins and
     * extensions instead of the versions they ask for. Maven reads them from the extension descriptor of its core,
     * {@code META-INF/maven/extension.xml}; its {@code CoreExports} component is not visible to a plugin.
     */
    private static Set<String> coreExports() throws MojoExecutionException {
        ExtensionDescriptorBuilder builder = new ExtensionDescriptorBuilder();
        Set<String> exports = new HashSet<>();
        try {
            Enumeration<URL> descriptors =
                    MavenSession.class.getClassLoader().getResources(builder.getExtensionDescriptorLocation());
            while (descriptors.hasMoreElements()) {
                try (InputStream in = descriptors.nextElement().openStream()) {
                    exports.addAll(builder.build(in).getExportedArtifacts());
                }
            }
        } catch (IOException e) {
            throw new MojoExecutionException("Unable to read the artifacts that Maven provides to the plugins", e);
        }
        return exports;
    }

    /**
     * The version of a parent: the build that the repository metadata selects for a snapshot parent that Maven has
     * taken from a repository, the version of the POM otherwise.
     */
    private String parentVersion(MavenProject parent) throws MojoExecutionException {
        if (isReadFromFileSystem(parent)) {
            return parent.getVersion();
        }
        return snapshotBuild(
                new DefaultArtifact(parent.getGroupId(), parent.getArtifactId(), "pom", parent.getVersion()),
                getProject().getRemoteProjectRepositories());
    }

    /**
     * Whether Maven has read the parent from the file system, through its relative path, rather than from the local
     * repository, where it puts the parents it takes from a remote one.
     */
    private boolean isReadFromFileSystem(MavenProject parent) {
        File file = parent.getFile();
        if (file == null) {
            return false;
        }
        File localRepository = session.getRepositorySession().getLocalRepository() != null
                ? session.getRepositorySession().getLocalRepository().getBasedir()
                : null;
        if (localRepository == null) {
            return true;
        }
        Path path = file.toPath().toAbsolutePath().normalize();
        return !path.startsWith(localRepository.toPath().toAbsolutePath().normalize());
    }

    /**
     * Checks a plugin or an extension, and the dependencies it runs with. They are collected the way Maven collects
     * them for the plugin's class realm: from the plugin's POM, together with the dependencies the project declares
     * for the plugin, all in runtime scope, so that each one, and the plugin itself, has the version Maven selects.
     *
     * @param extensionFilter the filter of the artifacts that the build extensions of the project export to the
     *                        plugins, {@code null} for none
     */
    private void checkRuntime(
            String kind,
            String groupId,
            String artifactId,
            String version,
            List<Dependency> dependencies,
            DependencyFilter extensionFilter,
            Collection<String> found)
            throws MojoExecutionException {
        if (groupId == null || artifactId == null) {
            return;
        }
        String owner = kind + " " + groupId + ":" + artifactId;
        if (version == null) {
            getLog().warn("The " + owner + " has no version; neither it nor its dependencies are checked.");
            return;
        }
        RepositorySystemSession repositorySession = session.getRepositorySession();
        ArtifactTypeRegistry typeRegistry = repositorySession.getArtifactTypeRegistry();
        CollectRequest request = new CollectRequest();
        request.setRequestContext("plugin");
        request.setRepositories(getProject().getRemotePluginRepositories());
        request.setRoot(new org.eclipse.aether.graph.Dependency(
                new DefaultArtifact(groupId, artifactId, "jar", version), null));
        for (Dependency dependency : dependencies) {
            org.eclipse.aether.graph.Dependency runtimeDependency =
                    RepositoryUtils.toDependency(dependency, typeRegistry);
            if (!JavaScopes.SYSTEM.equals(runtimeDependency.getScope())) {
                runtimeDependency = runtimeDependency.setScope(JavaScopes.RUNTIME);
            }
            request.addDependency(runtimeDependency);
        }
        DependencyNode root;
        try {
            root = repositorySystem
                    .collectDependencies(repositorySession, request)
                    .getRoot();
        } catch (DependencyCollectionException e) {
            throw new MojoExecutionException("Unable to collect the dependencies of " + owner, e);
        }
        // the root has the version selected for a range
        check(ruleService, kind, groupId, artifactId, snapshotBuild(root.getArtifact(), request.getRepositories()))
                .ifPresent(found::add);
        // sorted for a stable output, like the dependencies of the project
        TreeSet<String> lines = new TreeSet<>();
        List<DependencyNode> parents = new ArrayList<>();
        parents.add(root);
        checkChildren(" of " + owner, root, parents, new ArrayList<>(), extensionFilter, lines);
        found.addAll(lines);
    }

    /**
     * @param parents the nodes from {@code node} up to the root, the nearest first, as a {@link DependencyFilter}
     *                takes them
     */
    private void checkChildren(
            String owner,
            DependencyNode node,
            List<DependencyNode> parents,
            List<String> path,
            DependencyFilter extensionFilter,
            Collection<String> found)
            throws MojoExecutionException {
        for (DependencyNode child : node.getChildren()) {
            org.eclipse.aether.graph.Dependency dependency = child.getDependency();
            if (dependency == null
                    || JavaScopes.TEST.equals(dependency.getScope())
                    || JavaScopes.PROVIDED.equals(dependency.getScope())) {
                // not on the class path of the plugin
                continue;
            }
            org.eclipse.aether.artifact.Artifact artifact = child.getArtifact();
            // like the class realm of the plugin, leave out the artifact that Maven or a build extension supplies,
            // but not the dependencies it brings in
            boolean supplied = coreExports.contains(artifact.getGroupId() + ":" + artifact.getArtifactId())
                    || extensionFilter != null && !extensionFilter.accept(child, parents);
            if (!supplied) {
                String via = path.isEmpty() ? "" : " via " + String.join(" -> ", path);
                checkDependency(artifact, child.getRepositories(), owner + via).ifPresent(found::add);
            }
            path.add(artifact.toString());
            parents.add(0, child);
            checkChildren(owner, child, parents, path, extensionFilter, found);
            parents.remove(0);
            path.remove(path.size() - 1);
        }
    }

    /**
     * Returns the report line for a dependency if one of its ignored versions matches its version.
     */
    private Optional<String> checkDependency(
            org.eclipse.aether.artifact.Artifact artifact, List<RemoteRepository> repositories, String suffix)
            throws MojoExecutionException {
        String version = snapshotBuild(artifact, repositories);
        return check(
                ruleService,
                "dependency",
                artifact.getGroupId(),
                artifact.getArtifactId(),
                version,
                coordinates(
                        artifact.getGroupId(),
                        artifact.getArtifactId(),
                        version,
                        artifact.getExtension(),
                        artifact.getClassifier()),
                suffix);
    }

    /**
     * The dependency graph is only collected, not resolved, so that no artifact file has to be downloaded; a snapshot
     * then keeps its {@code -SNAPSHOT} version. This reads the repository metadata to find the build, e.g.
     * {@code 1.0-20250101.120000-1}, that a resolution would select. It stays {@code 1.0-SNAPSHOT} when there is no
     * timestamped build, e.g. for a snapshot installed locally, and for a project of the reactor: the build takes
     * that one from the reactor, whatever has been deployed.
     */
    private String snapshotBuild(org.eclipse.aether.artifact.Artifact artifact, List<RemoteRepository> repositories)
            throws MojoExecutionException {
        if (!artifact.getVersion().endsWith(Artifact.SNAPSHOT_VERSION)
                || reactor.contains(
                        ArtifactUtils.key(artifact.getGroupId(), artifact.getArtifactId(), artifact.getVersion()))) {
            return artifact.getVersion();
        }
        try {
            return repositorySystem
                    .resolveVersion(session.getRepositorySession(), new VersionRequest(artifact, repositories, null))
                    .getVersion();
        } catch (VersionResolutionException e) {
            throw new MojoExecutionException("Unable to resolve the snapshot version of " + artifact, e);
        }
    }

    private static Optional<String> check(
            RuleService ruleService, String kind, String groupId, String artifactId, String version) {
        return check(
                ruleService,
                kind,
                groupId,
                artifactId,
                version,
                coordinates(groupId, artifactId, version, null, null),
                "");
    }

    /**
     * Returns the report line for the artifact if one of its ignored versions matches its version. The rules select
     * the artifact by its group and artifact id only, so they apply to every classifier of it.
     *
     * <p>A snapshot resolved from a remote repository has a timestamped version, such as
     * {@code 1.0-20250101.120000-1}; it matches both the rules for that build and those for {@code 1.0-SNAPSHOT}.</p>
     */
    private static Optional<String> check(
            RuleService ruleService,
            String kind,
            String groupId,
            String artifactId,
            String version,
            String coordinates,
            String suffix) {
        if (groupId == null || artifactId == null || version == null) {
            return Optional.empty();
        }
        String baseVersion = ArtifactUtils.toSnapshotVersion(version);
        for (IgnoreVersion ignoreVersion : ruleService.getIgnoredVersions(groupId, artifactId)) {
            if (IgnoreVersionHelper.isVersionIgnored(version, ignoreVersion)
                    || !baseVersion.equals(version)
                            && IgnoreVersionHelper.isVersionIgnored(baseVersion, ignoreVersion)) {
                return Optional.of(kind + " " + coordinates + suffix + " (ignored by " + ignoreVersion + ")");
            }
        }
        return Optional.empty();
    }

    /**
     * {@code groupId:artifactId:version}, or {@code groupId:artifactId:extension:classifier:version} for an artifact
     * with a classifier, which tells apart the artifacts that share the other coordinates.
     */
    private static String coordinates(
            String groupId, String artifactId, String version, String extension, String classifier) {
        if (classifier == null || classifier.isEmpty()) {
            return groupId + ":" + artifactId + ":" + version;
        }
        return groupId + ":" + artifactId + ":" + extension + ":" + classifier + ":" + version;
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
