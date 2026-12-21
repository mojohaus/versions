package org.codehaus.mojo.versions;

/*
 * Copyright MojoHaus and Contributors
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 *  See the License for the specific language governing permissions and
 *  limitations under the License.
 */

import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;

import org.apache.maven.api.plugin.testing.Basedir;
import org.apache.maven.api.plugin.testing.InjectMojo;
import org.apache.maven.api.plugin.testing.MojoParameter;
import org.apache.maven.model.Model;
import org.apache.maven.model.io.xpp3.MavenXpp3Reader;
import org.apache.maven.plugin.MojoExecutionException;
import org.junit.jupiter.api.Test;

import static org.codehaus.mojo.versions.utils.TextAssertions.assertTextContains;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Scenarios of the {@code resolve-ranges} goal that used to be integration tests. Each test runs the POM of the
 * former IT against the versions of its test repository.
 */
@ProjectMojoTest
@Basedir("src/test/resources/org/codehaus/mojo/resolve-ranges")
class ResolveRangesMojoScenarioTest {

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "resolve-ranges-001/pom.xml")
    void resolvesEachRangeToItsHighestVersion(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        String pom = new String(Files.readAllBytes(mojo.getProject().getFile().toPath()), StandardCharsets.UTF_8);
        // [1.1, 2.0) of dummy-impl and [1.1.2, 1.1.3 ] of dummy-api, with a space before the bracket
        assertTextContains(pom, "<version>1.4</version>", "<version>1.1.3</version>");
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "unresolved-dependency/pom.xml")
    void leavesAnUnresolvableRangeInPlaceByDefault(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        String pom = new String(Files.readAllBytes(mojo.getProject().getFile().toPath()), StandardCharsets.UTF_8);
        assertTextContains(pom, "<version>[98.0,99.0]</version>");
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "unresolved-dependency/pom.xml")
    @MojoParameter(name = "failIfNotResolved", value = "true")
    void failsOnAnUnresolvableDependencyRange(ResolveRangesMojo mojo) {
        mojo.repositorySystem = ItRepository.repositorySystem();

        MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
        assertTrue(e.getMessage().contains("localhost:dummy-api"), e.getMessage());
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "unresolved-property/pom.xml")
    @MojoParameter(name = "failIfNotResolved", value = "true")
    @MojoParameter(name = "processDependencies", value = "false")
    void failsOnAnUnresolvablePropertyRange(ResolveRangesMojo mojo) {
        mojo.repositorySystem = ItRepository.repositorySystem();

        MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
        assertTrue(e.getMessage().contains("${api}"), e.getMessage());
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "managed-unresolvable-range/pom.xml")
    @MojoParameter(name = "failIfNotResolved", value = "true")
    @MojoParameter(name = "processDependencies", value = "false")
    void failsOnAnUnresolvableManagedRangeNextToADirectDependency(ResolveRangesMojo mojo) {
        mojo.repositorySystem = ItRepository.repositorySystem();

        MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
        assertTrue(e.getMessage().contains("localhost:dummy-api"), e.getMessage());
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "managed-range/pom.xml")
    @MojoParameter(name = "processDependencies", value = "false")
    void resolvesAManagedRangeAgainstItsOwnConstraint(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        String pom = new String(Files.readAllBytes(mojo.getProject().getFile().toPath()), StandardCharsets.UTF_8);
        // the managed range resolves to its highest version; the direct dependency keeps its own version
        assertTextContains(pom, "<version>1.1.3</version>", "<version>1.1.1</version>");
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "managed-range-overlap/pom.xml")
    @MojoParameter(name = "processDependencies", value = "false")
    void leavesADirectDependencyInsideTheManagedRangeAlone(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        Model model;
        try (Reader reader = Files.newBufferedReader(mojo.getProject().getFile().toPath(), StandardCharsets.UTF_8)) {
            model = new MavenXpp3Reader().read(reader);
        }
        // project/dependencyManagement/dependencies
        assertEquals(
                "1.1.3",
                model.getDependencyManagement().getDependencies().get(0).getVersion());
        // project/dependencies
        assertEquals("1.1.2", model.getDependencies().get(0).getVersion());
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "resolve-ranges-001/pom.xml")
    @MojoParameter(name = "failIfNotResolved", value = "true")
    void resolvableRangesPassWithFailIfNotResolved(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        String pom = new String(Files.readAllBytes(mojo.getProject().getFile().toPath()), StandardCharsets.UTF_8);
        assertTextContains(pom, "<version>1.4</version>", "<version>1.1.3</version>");
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "singleton-managed-range/pom.xml")
    @MojoParameter(name = "processDependencies", value = "false")
    void resolvesASingleVersionManagedRange(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        String pom = new String(Files.readAllBytes(mojo.getProject().getFile().toPath()), StandardCharsets.UTF_8);
        // [1.1.2] has no comma, but it is a range like [1.1.2,1.1.2]
        assertTextContains(pom, "<version>1.1.2</version>");
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "singleton-property-range/pom.xml")
    void resolvesASingleVersionPropertyRange(ResolveRangesMojo mojo) throws Exception {
        mojo.repositorySystem = ItRepository.repositorySystem();
        mojo.execute();

        String pom = new String(Files.readAllBytes(mojo.getProject().getFile().toPath()), StandardCharsets.UTF_8);
        assertTextContains(pom, "<api>1.1.2</api>");
    }

    @Test
    @InjectMojo(goal = "resolve-ranges", pom = "unresolved-singleton-range/pom.xml")
    @MojoParameter(name = "failIfNotResolved", value = "true")
    void failsOnAnUnresolvableSingleVersionRange(ResolveRangesMojo mojo) {
        mojo.repositorySystem = ItRepository.repositorySystem();

        MojoExecutionException e = assertThrows(MojoExecutionException.class, mojo::execute);
        assertTrue(e.getMessage().contains("localhost:dummy-api"), e.getMessage());
    }
}
