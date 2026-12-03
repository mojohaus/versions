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

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.stream.Collectors;

import org.apache.maven.artifact.Artifact;
import org.apache.maven.artifact.DefaultArtifact;
import org.apache.maven.model.Build;
import org.apache.maven.model.Dependency;
import org.apache.maven.model.Extension;
import org.apache.maven.model.Model;
import org.apache.maven.model.Plugin;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugin.testing.stubs.DefaultArtifactHandlerStub;
import org.apache.maven.project.MavenProject;
import org.codehaus.mojo.versions.model.IgnoreVersion;
import org.codehaus.mojo.versions.model.Rule;
import org.codehaus.mojo.versions.model.RuleSet;
import org.codehaus.mojo.versions.utils.TestUtils;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.collection.CollectRequest;
import org.eclipse.aether.collection.CollectResult;
import org.eclipse.aether.graph.DefaultDependencyNode;
import org.eclipse.aether.graph.DependencyNode;
import org.eclipse.aether.resolution.VersionRequest;
import org.eclipse.aether.resolution.VersionResult;
import org.eclipse.aether.util.artifact.DefaultArtifactTypeRegistry;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static java.util.Collections.singletonList;
import static org.codehaus.mojo.versions.utils.MockUtils.mockMavenSession;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class DisplayIgnoredVersionsMojoTest {

    private Path tempDir;

    private Path outputFile;

    private DisplayIgnoredVersionsMojo mojo;

    /** The dependencies of the requests to collect the runtime of a plugin or an extension. */
    private final List<String> collectedDependencies = new java.util.ArrayList<>();

    @BeforeEach
    void setUp() throws Exception {
        tempDir = TestUtils.createTempDir("display-ignored-versions");
        outputFile = tempDir.resolve("output.txt");
        RepositorySystem repositorySystem = mock(RepositorySystem.class);
        when(repositorySystem.collectDependencies(any(), any())).thenAnswer(invocation -> {
            CollectRequest request = invocation.getArgument(1);
            request.getDependencies().forEach(d -> collectedDependencies.add(d.toString()));
            return new CollectResult(request).setRoot(runtimeOf(request));
        });
        // the builds in the repository metadata of the remote snapshots
        when(repositorySystem.resolveVersion(any(), any())).thenAnswer(invocation -> {
            VersionRequest request = invocation.getArgument(1);
            org.eclipse.aether.artifact.Artifact artifact = request.getArtifact();
            String version;
            switch (artifact.getArtifactId()) {
                case "any-build":
                    version = "1.0-20250101.120000-1";
                    break;
                case "plugin-build":
                    version = "2.0-20250101.120000-2";
                    break;
                default:
                    version = artifact.getVersion();
            }
            return new VersionResult(request).setVersion(version);
        });
        mojo = new DisplayIgnoredVersionsMojo(null, repositorySystem, null, null) {
            {
                setProject(createProject());
                reactorProjects = Collections.emptyList();
                session = mockMavenSession();
                when(session.getRepositorySession().getArtifactTypeRegistry())
                        .thenReturn(new DefaultArtifactTypeRegistry());
                mojoExecution = mock(MojoExecution.class);
            }
        };
        mojo.ruleSet = ruleSet();
        mojo.logOutput = false;
        mojo.outputFile = outputFile.toFile();
        mojo.outputEncoding = "UTF-8";
        mojo.setPluginContext(new HashMap<>());
    }

    @AfterEach
    void tearDown() throws IOException {
        TestUtils.tearDownTempDir(tempDir);
    }

    private static RuleSet ruleSet() {
        RuleSet ruleSet = new RuleSet();
        ruleSet.setRules(Arrays.asList(
                rule("broken.group", "*", ignoreVersion("exact", "1.0.1"), ignoreVersion("regex", "2\\.0\\..*")),
                rule("plugin.group", "broken-plugin", ignoreVersion("exact", "3.0")),
                rule("parent.group", "*", ignoreVersion("range", "[5.0,6.0)")),
                rule(
                        "snapshot.group",
                        "*",
                        ignoreVersion("exact", "1.0-SNAPSHOT"),
                        ignoreVersion("exact", "2.0-20250101.120000-2"))));
        return ruleSet;
    }

    private static Rule rule(String groupId, String artifactId, IgnoreVersion... ignoreVersions) {
        Rule rule = new Rule();
        rule.setGroupId(groupId);
        rule.setArtifactId(artifactId);
        rule.setIgnoreVersions(Arrays.asList(ignoreVersions));
        return rule;
    }

    private static IgnoreVersion ignoreVersion(String type, String version) {
        IgnoreVersion ignoreVersion = new IgnoreVersion();
        ignoreVersion.setType(type);
        ignoreVersion.setVersion(version);
        return ignoreVersion;
    }

    /**
     * The graph the resolver would collect: the dependencies declared for the plugin, followed by those of its POM.
     */
    private static DependencyNode runtimeOf(CollectRequest request) {
        DefaultDependencyNode root = new DefaultDependencyNode(request.getRoot());
        List<DependencyNode> children = request.getDependencies().stream()
                .map(DefaultDependencyNode::new)
                .collect(Collectors.toList());
        switch (request.getRoot().getArtifact().getArtifactId()) {
            case "good-plugin":
                DefaultDependencyNode middle = node("other.group:middle:jar:1.2", "runtime");
                middle.setChildren(singletonList(node("broken.group:native:so:linux-x86_64:2.0.1", "runtime")));
                children.add(middle);
                children.add(node("broken.group:test-only:jar:1.0.1", "test"));
                children.add(node("snapshot.group:plugin-build:jar:2.0-SNAPSHOT", "runtime"));
                break;
            case "extension":
                children.add(node("broken.group:extension-dependency:jar:1.0.1", "compile"));
                break;
            default:
        }
        root.setChildren(children);
        return root;
    }

    private static DefaultDependencyNode node(String coordinates, String scope) {
        return new DefaultDependencyNode(new org.eclipse.aether.graph.Dependency(
                new org.eclipse.aether.artifact.DefaultArtifact(coordinates), scope));
    }

    private static MavenProject createProject() {
        MavenProject grandParent = new MavenProject();
        grandParent.setGroupId("parent.group");
        grandParent.setArtifactId("grand-parent");
        grandParent.setVersion("5.2");

        MavenProject parent = new MavenProject();
        parent.setGroupId("parent.group");
        parent.setArtifactId("parent");
        parent.setVersion("6.0");
        parent.setParent(grandParent);

        Model model = new Model();
        model.setGroupId("project.group");
        model.setArtifactId("project");
        model.setVersion("1.0");
        model.setBuild(new Build());
        MavenProject project = new MavenProject(model);
        project.setParent(parent);
        project.setArtifacts(new LinkedHashSet<>(Arrays.asList(
                artifact("broken.group", "direct", "1.0.1", "project.group:project:1.0"),
                artifact("good.group", "lib", "1.0.1", "project.group:project:1.0"),
                artifact(
                        "broken.group",
                        "transitive",
                        "2.0.3",
                        "project.group:project:1.0",
                        "good.group:lib:1.0.1",
                        "other.group:middle:1.2"),
                artifact("broken.group", "fixed", "1.0.2", "project.group:project:1.0"),
                classifiedArtifact("broken.group", "direct", "1.0.1", "tests", "project.group:project:1.0"),
                artifact("snapshot.group", "any-build", "1.0-SNAPSHOT", "project.group:project:1.0"),
                artifact("snapshot.group", "local", "1.0-SNAPSHOT", "project.group:project:1.0"),
                artifact("snapshot.group", "broken-build", "2.0-20250101.120000-2", "project.group:project:1.0"),
                artifact("snapshot.group", "other-build", "2.0-20250102.080000-3", "project.group:project:1.0"))));

        Plugin brokenPlugin = new Plugin();
        brokenPlugin.setGroupId("plugin.group");
        brokenPlugin.setArtifactId("broken-plugin");
        brokenPlugin.setVersion("3.0");
        Plugin goodPlugin = new Plugin();
        goodPlugin.setGroupId("plugin.group");
        goodPlugin.setArtifactId("good-plugin");
        goodPlugin.setVersion("3.0");
        Dependency pluginDependency = new Dependency();
        pluginDependency.setGroupId("broken.group");
        pluginDependency.setArtifactId("plugin-dependency");
        pluginDependency.setVersion("2.0.0");
        goodPlugin.setDependencies(singletonList(pluginDependency));
        model.getBuild().setPlugins(Arrays.asList(brokenPlugin, goodPlugin));

        Extension extension = new Extension();
        extension.setGroupId("broken.group");
        extension.setArtifactId("extension");
        extension.setVersion("1.0.1");
        model.getBuild().setExtensions(singletonList(extension));
        return project;
    }

    private static Artifact artifact(String groupId, String artifactId, String version, String... trail) {
        return classifiedArtifact(groupId, artifactId, version, null, trail);
    }

    private static Artifact classifiedArtifact(
            String groupId, String artifactId, String version, String classifier, String... trail) {
        Artifact artifact = new DefaultArtifact(
                groupId, artifactId, version, "compile", "jar", classifier, new DefaultArtifactHandlerStub("jar"));
        List<String> dependencyTrail = new java.util.ArrayList<>(Arrays.asList(trail));
        dependencyTrail.add(artifact.getId());
        artifact.setDependencyTrail(dependencyTrail);
        return artifact;
    }

    @Test
    void reportsEveryArtifactUsedInAnIgnoredVersion() throws Exception {
        mojo.execute();

        assertEquals(
                Arrays.asList(
                        "The following artifacts are used in a version that the version rules ignore:",
                        "  parent parent.group:grand-parent:5.2 (ignored by [5.0,6.0) (range))",
                        "  dependency broken.group:direct:1.0.1 (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:direct:jar:tests:1.0.1 (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:transitive:2.0.3 via good.group:lib:1.0.1 -> other.group:middle:1.2"
                                + " (ignored by 2\\.0\\..* (regex))",
                        "  dependency snapshot.group:any-build:1.0-20250101.120000-1 (ignored by 1.0-SNAPSHOT (exact))",
                        "  dependency snapshot.group:broken-build:2.0-20250101.120000-2"
                                + " (ignored by 2.0-20250101.120000-2 (exact))",
                        "  dependency snapshot.group:local:1.0-SNAPSHOT (ignored by 1.0-SNAPSHOT (exact))",
                        "  plugin plugin.group:broken-plugin:3.0 (ignored by 3.0 (exact))",
                        "  dependency broken.group:native:so:linux-x86_64:2.0.1 of plugin plugin.group:good-plugin"
                                + " via other.group:middle:jar:1.2 (ignored by 2\\.0\\..* (regex))",
                        "  dependency broken.group:plugin-dependency:2.0.0 of plugin plugin.group:good-plugin"
                                + " (ignored by 2\\.0\\..* (regex))",
                        "  dependency snapshot.group:plugin-build:2.0-20250101.120000-2 of plugin plugin.group:good-plugin"
                                + " (ignored by 2.0-20250101.120000-2 (exact))",
                        "  extension broken.group:extension:1.0.1 (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:extension-dependency:1.0.1 of extension broken.group:extension"
                                + " (ignored by 1.0.1 (exact))"),
                Files.readAllLines(outputFile, StandardCharsets.UTF_8));
    }

    @Test
    void collectsPluginDependenciesInRuntimeScope() throws Exception {
        mojo.execute();

        assertEquals(singletonList("broken.group:plugin-dependency:jar:2.0.0 (runtime)"), collectedDependencies);
    }

    @Test
    void failsWhenRequested() {
        mojo.failOnIgnoredVersions = true;

        MojoFailureException e = assertThrows(MojoFailureException.class, mojo::execute);
        assertEquals("The project uses 13 artifact(s) in a version that the version rules ignore", e.getMessage());
    }

    @Test
    void appliesIgnoredVersionsParameter() throws Exception {
        mojo.ruleSet = null;
        mojo.ignoredVersions = Collections.singleton("1\\.0\\.2");
        mojo.failOnIgnoredVersions = true;

        assertThrows(MojoFailureException.class, mojo::execute);
        assertEquals(
                Arrays.asList(
                        "The following artifacts are used in a version that the version rules ignore:",
                        "  dependency broken.group:fixed:1.0.2 (ignored by 1\\.0\\.2 (regex))"),
                Files.readAllLines(outputFile, StandardCharsets.UTF_8));
    }

    @Test
    void reportsNothingWithoutIgnoredVersions() throws Exception {
        mojo.ruleSet = null;
        mojo.failOnIgnoredVersions = true;

        mojo.execute();

        assertEquals(
                singletonList("The project uses no artifact in an ignored version."),
                Files.readAllLines(outputFile, StandardCharsets.UTF_8));
    }
}
