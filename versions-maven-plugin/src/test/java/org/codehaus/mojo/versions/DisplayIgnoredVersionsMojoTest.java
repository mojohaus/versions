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

import org.apache.maven.artifact.Artifact;
import org.apache.maven.artifact.DefaultArtifact;
import org.apache.maven.model.Build;
import org.apache.maven.model.Dependency;
import org.apache.maven.model.Extension;
import org.apache.maven.model.Model;
import org.apache.maven.model.Plugin;
import org.apache.maven.plugin.MojoExecution;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugin.testing.stubs.DefaultArtifactHandlerStub;
import org.apache.maven.project.MavenProject;
import org.codehaus.mojo.versions.model.IgnoreVersion;
import org.codehaus.mojo.versions.model.Rule;
import org.codehaus.mojo.versions.model.RuleSet;
import org.codehaus.mojo.versions.utils.TestUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static java.util.Collections.singletonList;
import static org.codehaus.mojo.versions.utils.MockUtils.mockMavenSession;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

class DisplayIgnoredVersionsMojoTest {

    private Path tempDir;

    private Path outputFile;

    private DisplayIgnoredVersionsMojo mojo;

    @BeforeEach
    void setUp() throws IOException, MojoExecutionException {
        tempDir = TestUtils.createTempDir("display-ignored-versions");
        outputFile = tempDir.resolve("output.txt");
        mojo = new DisplayIgnoredVersionsMojo(null, null, null, null) {
            {
                setProject(createProject());
                reactorProjects = Collections.emptyList();
                session = mockMavenSession();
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
                rule("parent.group", "*", ignoreVersion("range", "[5.0,6.0)"))));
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
                artifact("broken.group", "fixed", "1.0.2", "project.group:project:1.0"))));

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
        Artifact artifact = new DefaultArtifact(
                groupId, artifactId, version, "compile", "jar", null, new DefaultArtifactHandlerStub("jar"));
        List<String> dependencyTrail = new java.util.ArrayList<>(Arrays.asList(trail));
        dependencyTrail.add(groupId + ":" + artifactId + ":jar:" + version);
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
                        "  dependency broken.group:transitive:2.0.3 via good.group:lib:1.0.1 -> other.group:middle:1.2"
                                + " (ignored by 2\\.0\\..* (regex))",
                        "  plugin plugin.group:broken-plugin:3.0 (ignored by 3.0 (exact))",
                        "  dependency broken.group:plugin-dependency:2.0.0 of plugin plugin.group:good-plugin"
                                + " (ignored by 2\\.0\\..* (regex))",
                        "  extension broken.group:extension:1.0.1 (ignored by 1.0.1 (exact))"),
                Files.readAllLines(outputFile, StandardCharsets.UTF_8));
    }

    @Test
    void failsWhenRequested() {
        mojo.failOnIgnoredVersions = true;

        MojoFailureException e = assertThrows(MojoFailureException.class, mojo::execute);
        assertEquals("The project uses 6 artifact(s) in a version that the version rules ignore", e.getMessage());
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
