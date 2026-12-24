# AGENTS.md for versions

The [MojoHaus contributing guide](https://github.com/mojohaus/.github/blob/master/CONTRIBUTING.md) covers the build, formatting, compatibility and pull requests. In short: one concern per pull request, a bug fix carries a test that fails without it, ask on the issue before changing a goal, parameter or default, and report vulnerabilities privately. This file adds only what is easy to miss here; [versions-maven-plugin/AGENTS.md](versions-maven-plugin/AGENTS.md) covers the integration tests.

## Modules

- `versions-maven-plugin`: goals, reports and their tests.
- `versions-common`: version lookup, version rules and POM rewriting.
- `versions-api`: change recording (`ChangeRecorder`, `VersionChange`).
- `versions-model` and `versions-model-report`: Modello models. Edit the `.mdo` files, not the generated classes.
- `versions-enforcer`: Enforcer rules, with their own integration tests.
- `versions-test`: shared test utilities. Its public classes need complete Javadoc, including `@param`, or the site build fails.

## Code

- animal-sniffer checks main code against the Java 8 API.
- The plugin compiles against Maven 3.9.x and Resolver 1.9.x (`mavenVersion` in the root POM) so that it keeps running on Maven 3.9.0. Do not move either to 3.10 or 2.x.
- Protected methods of the mojo base classes, such as `AbstractVersionsUpdaterMojo`, are API for subclasses in other plugins. Deprecate them; remove them only in a major version.

## Tests

- Mojo tests use `@ProjectMojoTest` and a `ProjectMojos` parameter, whose `lookup(goal, pomDir)` builds the project from the test POM as a real build does. `ItRepository` offers the versions in `src/it-repo`; tests never resolve real-world artifacts. For text output, use `TextAssertions` from `versions-test`.
- POMs under `src/it`, `src/it-repo` and `src/test/resources` pin old versions on purpose, some with known vulnerabilities. Do not update them, and close security-update pull requests for them.
- Mockito stays below 5 because the build runs on JDK 8, and plexus-xml below 4 because 4.x needs the Maven 4 XML API.

## Documentation

- A goal or parameter is documented in its Javadoc: give a new `@Parameter` a description, its default and `@since`.
- `versions-api/src/site/markdown` documents the extension API, and `versions-enforcer/src/site/markdown/index.md` the `maxDependencyUpdates` rule.
- Never rename a published page or heading; both are URLs. Keep the module's `site.xml` in sync when you add or remove a page.
- Only pages that use Velocity are `.md.vm`. Examples show the plugin without a version, or with `<version><!-- latest release --></version>`, and never a snapshot unless snapshots are the subject.
- Spotless also formats Markdown, including tables.

