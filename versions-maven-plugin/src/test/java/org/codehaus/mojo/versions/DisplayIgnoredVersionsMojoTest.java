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

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.stream.Collectors;

import org.apache.maven.artifact.Artifact;
import org.apache.maven.artifact.DefaultArtifact;
import org.apache.maven.model.Extension;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugin.testing.stubs.DefaultArtifactHandlerStub;
import org.apache.maven.project.MavenProject;
import org.codehaus.mojo.versions.model.IgnoreVersion;
import org.codehaus.mojo.versions.model.Rule;
import org.codehaus.mojo.versions.model.RuleSet;
import org.codehaus.mojo.versions.utils.TestLog;
import org.codehaus.mojo.versions.utils.TestUtils;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.collection.CollectRequest;
import org.eclipse.aether.collection.CollectResult;
import org.eclipse.aether.graph.DefaultDependencyNode;
import org.eclipse.aether.graph.DependencyNode;
import org.eclipse.aether.resolution.VersionRequest;
import org.eclipse.aether.resolution.VersionResult;
import org.eclipse.aether.util.filter.ExclusionsDependencyFilter;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static java.util.Collections.singletonList;
import static org.apache.maven.api.plugin.testing.MojoExtension.setVariableValueToObject;
import static org.codehaus.mojo.versions.utils.TextAssertions.assertTextContains;
import static org.codehaus.mojo.versions.utils.TextAssertions.assertTextNotContains;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@ProjectMojoTest
class DisplayIgnoredVersionsMojoTest {

    private static final Path PROJECT =
            Paths.get("src/test/resources/org/codehaus/mojo/display-ignored-versions/project");

    private Path tempDir;

    private Path outputFile;

    private DisplayIgnoredVersionsMojo mojo;

    private RepositorySystem repositorySystem;

    /** The dependencies of the requests to collect the runtime of a plugin or an extension. */
    private final List<String> collectedDependencies = new ArrayList<>();

    @BeforeEach
    void setUp(ProjectMojos mojos) throws Exception {
        tempDir = TestUtils.createTempDir("display-ignored-versions");
        outputFile = tempDir.resolve("output.txt");
        repositorySystem = mock(RepositorySystem.class);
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
                case "snapshot-plugin":
                case "repository-parent":
                    version = "1.0-20250101.120000-1";
                    break;
                case "plugin-build":
                case "range-extension":
                case "sibling":
                    version = "2.0-20250101.120000-2";
                    break;
                default:
                    version = artifact.getVersion();
            }
            return new VersionResult(request).setVersion(version);
        });

        mojo = mojos.lookup("display-ignored-versions", PROJECT);
        mojo.repositorySystem = repositorySystem;
        mojo.getProject().setArtifacts(dependencies());
        // added here: the project builder of the test cannot resolve the extensions of a POM
        mojo.getProject().getBuild().addExtension(extension("broken.group", "extension", "1.0.1"));
        mojo.getProject()
                .getBuild()
                .addExtension(extension("snapshot.group", "range-extension", "[2.0-SNAPSHOT,2.0-SNAPSHOT]"));
        mojo.getProject().getBuild().addExtension(extension("broken.group", "versionless-extension", null));
        mojo.ruleSet = ruleSet();
        mojo.logOutput = false;
        mojo.outputFile = outputFile.toFile();
        mojo.outputEncoding = "UTF-8";
    }

    @AfterEach
    void tearDown() throws IOException {
        TestUtils.tearDownTempDir(tempDir);
    }

    private static Extension extension(String groupId, String artifactId, String version) {
        Extension extension = new Extension();
        extension.setGroupId(groupId);
        extension.setArtifactId(artifactId);
        extension.setVersion(version);
        return extension;
    }

    private static RuleSet ruleSet() {
        RuleSet ruleSet = new RuleSet();
        ruleSet.setRules(Arrays.asList(
                rule("broken.group", "*", ignoreVersion("exact", "1.0.1"), ignoreVersion("regex", "2\\.0\\..*")),
                rule("plugin.group", "broken-plugin", ignoreVersion("exact", "3.0")),
                rule("parent.group", "*", ignoreVersion("range", "[5.0,6.0)")),
                rule("org.slf4j", "slf4j-api", ignoreVersion("exact", "1.7.36")),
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
     * The graph the resolver would collect: the root in the version it selects, then the dependencies declared for
     * the plugin, followed by those of its POM.
     */
    private static DependencyNode runtimeOf(CollectRequest request) {
        org.eclipse.aether.artifact.Artifact rootArtifact = request.getRoot().getArtifact();
        String version = rootArtifact.getVersion();
        if (version.startsWith("[")) {
            // [v,v] selects v
            version = version.substring(1, version.indexOf(','));
        }
        DefaultDependencyNode root =
                new DefaultDependencyNode(request.getRoot().setArtifact(rootArtifact.setVersion(version)));
        List<DependencyNode> children = request.getDependencies().stream()
                .map(DefaultDependencyNode::new)
                .collect(Collectors.toList());
        switch (rootArtifact.getArtifactId()) {
            case "good-plugin":
                DefaultDependencyNode middle = node("other.group:middle:jar:1.2", "runtime");
                middle.setChildren(singletonList(node("broken.group:native:so:linux-x86_64:2.0.1", "runtime")));
                children.add(middle);
                children.add(node("broken.group:test-only:jar:1.0.1", "test"));
                children.add(node("snapshot.group:plugin-build:jar:2.0-SNAPSHOT", "runtime"));
                // supplied by Maven core, but not what it brings in
                DefaultDependencyNode core = node("org.slf4j:slf4j-api:jar:1.7.36", "runtime");
                core.setChildren(singletonList(node("broken.group:below-core:jar:1.0.1", "runtime")));
                children.add(core);
                // supplied by a build extension of the project when the test sets its filter
                DefaultDependencyNode exported = node("broken.group:extension-export:jar:1.0.1", "runtime");
                exported.setChildren(singletonList(node("broken.group:below-export:jar:1.0.1", "runtime")));
                children.add(exported);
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

    private static LinkedHashSet<Artifact> dependencies() {
        return new LinkedHashSet<>(Arrays.asList(
                artifact("broken.group", "direct", "1.0.1", null, "project.group:project:1.0"),
                artifact("good.group", "lib", "1.0.1", null, "project.group:project:1.0"),
                artifact(
                        "broken.group",
                        "transitive",
                        "2.0.3",
                        null,
                        "project.group:project:1.0",
                        "good.group:lib:1.0.1",
                        "other.group:middle:1.2"),
                artifact("broken.group", "fixed", "1.0.2", null, "project.group:project:1.0"),
                artifact("broken.group", "direct", "1.0.1", "tests", "project.group:project:1.0"),
                artifact("snapshot.group", "any-build", "1.0-SNAPSHOT", null, "project.group:project:1.0"),
                artifact("snapshot.group", "local", "1.0-SNAPSHOT", null, "project.group:project:1.0"),
                artifact("snapshot.group", "broken-build", "2.0-20250101.120000-2", null, "project.group:project:1.0"),
                artifact("snapshot.group", "other-build", "2.0-20250102.080000-3", null, "project.group:project:1.0")));
    }

    private static Artifact artifact(
            String groupId, String artifactId, String version, String classifier, String... trail) {
        Artifact artifact = new DefaultArtifact(
                groupId, artifactId, version, "compile", "jar", classifier, new DefaultArtifactHandlerStub("jar"));
        List<String> dependencyTrail = new ArrayList<>(Arrays.asList(trail));
        dependencyTrail.add(artifact.getId());
        artifact.setDependencyTrail(dependencyTrail);
        return artifact;
    }

    private List<String> output() throws IOException {
        return Files.readAllLines(outputFile, StandardCharsets.UTF_8);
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
                        "  dependency broken.group:below-core:1.0.1 of plugin plugin.group:good-plugin"
                                + " via org.slf4j:slf4j-api:jar:1.7.36 (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:below-export:1.0.1 of plugin plugin.group:good-plugin"
                                + " via broken.group:extension-export:jar:1.0.1 (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:extension-export:1.0.1 of plugin plugin.group:good-plugin"
                                + " (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:native:so:linux-x86_64:2.0.1 of plugin plugin.group:good-plugin"
                                + " via other.group:middle:jar:1.2 (ignored by 2\\.0\\..* (regex))",
                        "  dependency broken.group:plugin-dependency:2.0.0 of plugin plugin.group:good-plugin"
                                + " (ignored by 2\\.0\\..* (regex))",
                        "  dependency snapshot.group:plugin-build:2.0-20250101.120000-2"
                                + " of plugin plugin.group:good-plugin"
                                + " (ignored by 2.0-20250101.120000-2 (exact))",
                        "  plugin snapshot.group:snapshot-plugin:1.0-20250101.120000-1"
                                + " (ignored by 1.0-SNAPSHOT (exact))",
                        "  extension broken.group:extension:1.0.1 (ignored by 1.0.1 (exact))",
                        "  dependency broken.group:extension-dependency:1.0.1 of extension broken.group:extension"
                                + " (ignored by 1.0.1 (exact))",
                        "  extension snapshot.group:range-extension:2.0-20250101.120000-2"
                                + " (ignored by 2.0-20250101.120000-2 (exact))"),
                output());
    }

    @Test
    void leavesOutTheArtifactsThatABuildExtensionExports() throws Exception {
        mojo.getProject()
                .setExtensionDependencyFilter(
                        new ExclusionsDependencyFilter(singletonList("broken.group:extension-export")));

        mojo.execute();

        List<String> output = output();
        assertFalse(
                output.stream().anyMatch(l -> l.contains("dependency broken.group:extension-export")),
                output::toString);
        // but not the dependencies it brings in
        assertTrue(output.stream().anyMatch(l -> l.contains("dependency broken.group:below-export")), output::toString);
    }

    @Test
    void collectsPluginDependenciesInRuntimeScope() throws Exception {
        mojo.execute();

        assertEquals(singletonList("broken.group:plugin-dependency:jar:2.0.0 (runtime)"), collectedDependencies);
    }

    @Test
    void warnsAboutAnExtensionWithoutVersion() throws Exception {
        TestLog log = new TestLog();
        setVariableValueToObject(mojo, "log", log);

        mojo.execute();

        assertTrue(
                log.getLoggedMessages().stream()
                        .anyMatch(m -> m.getLeft() == TestLog.LogLevel.WARN
                                && m.getMiddle()
                                        .toString()
                                        .equals("The extension broken.group:versionless-extension has no version;"
                                                + " neither it nor its dependencies are checked.")),
                log.getLoggedMessages()::toString);
    }

    @Test
    void checksAParentFromARepositoryInItsBuild() throws Exception {
        mojo.getProject().setParent(snapshotParent(null));

        mojo.execute();

        assertTextContains(
                String.join("\n", output()),
                "  parent snapshot.group:repository-parent:1.0-20250101.120000-1 (ignored by 1.0-SNAPSHOT (exact))");
    }

    @Test
    void keepsTheVersionOfAParentFromTheFileSystem() throws Exception {
        mojo.getProject().setParent(snapshotParent(tempDir.resolve("pom.xml").toFile()));

        mojo.execute();

        assertTextContains(
                String.join("\n", output()),
                "  parent snapshot.group:repository-parent:1.0-SNAPSHOT (ignored by 1.0-SNAPSHOT (exact))");
    }

    private static MavenProject snapshotParent(File file) {
        MavenProject parent = new MavenProject();
        parent.setGroupId("snapshot.group");
        parent.setArtifactId("repository-parent");
        parent.setVersion("1.0-SNAPSHOT");
        parent.setFile(file);
        return parent;
    }

    @Test
    void keepsTheVersionOfASnapshotOfTheReactor() throws Exception {
        mojo.getProject()
                .setArtifacts(new LinkedHashSet<>(singletonList(
                        artifact("snapshot.group", "sibling", "2.0-SNAPSHOT", null, "project.group:project:1.0"))));
        MavenProject sibling = new MavenProject();
        sibling.setGroupId("snapshot.group");
        sibling.setArtifactId("sibling");
        sibling.setVersion("2.0-SNAPSHOT");
        doReturn(Arrays.asList(mojo.getProject(), sibling)).when(mojo.session).getProjects();

        mojo.execute();

        // the deployed build 2.0-20250101.120000-2 is ignored, but the build takes the sibling from the reactor
        assertTextNotContains(String.join("\n", output()), "snapshot.group:sibling");
    }

    @Test
    void failsWhenRequested() {
        mojo.failOnIgnoredVersions = true;

        MojoFailureException e = assertThrows(MojoFailureException.class, mojo::execute);
        assertEquals("The project uses 18 artifact(s) in a version that the version rules ignore", e.getMessage());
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
                output());
    }

    @Test
    void reportsNothingWithoutIgnoredVersions() throws Exception {
        mojo.ruleSet = null;
        mojo.failOnIgnoredVersions = true;

        mojo.execute();

        assertEquals(singletonList("The project uses no artifact in an ignored version."), output());
    }

    @Test
    void skipsEverythingWhenSkipIsSet() throws Exception {
        mojo.skip = true;
        mojo.failOnIgnoredVersions = true;
        TestLog log = new TestLog();
        setVariableValueToObject(mojo, "log", log);

        mojo.execute();

        assertFalse(Files.exists(outputFile));
        verify(repositorySystem, never()).collectDependencies(any(), any());
        assertTrue(log.getLoggedMessages().stream()
                .anyMatch(m -> m.getMiddle().toString().contains("Skipping execution")));
    }
}
