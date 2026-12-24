# AGENTS.md for versions

For everyone who changes this repository, people and coding agents alike.

## Commands

Run from the repository root (integration tests have their own commands in [versions-maven-plugin/AGENTS.md](versions-maven-plugin/AGENTS.md)), with JDK 17 or later; the formatter needs 17, and CI also builds on JDK 8, 21 and 25.

|               Task                |                         Command                         |
|-----------------------------------|---------------------------------------------------------|
| Build with unit tests             | `mvn install`                                           |
| One test                          | `mvn test -pl versions-common -Dtest=ClassName`         |
| Full check with integration tests | `mvn -P run-its verify`                                 |
| Format                            | `mvn spotless:apply` (check only: `mvn spotless:check`) |

## Done

Before you open a pull request:

- `mvn spotless:apply` ran before every commit and its result is committed. Commit only the files you changed; anything else the formatter rewrites is a separate pull request.
- The full check above ran and passed. If you skipped a check, the pull request says which one and why.
- Javadoc, `@since` and site pages that describe the changed behaviour are updated in the same pull request. A goal or parameter is documented in its Javadoc: give a new `@Parameter` a description, its default and `@since`. Never rename a published page or heading; both are URLs. Update `README.md` when what the plugin does or its Maven and JDK floor changes, and this file when a change adds a convention, build gate or fixture.

## Scope

- One concern per pull request: no unrequested refactors, dependency bumps or reformatting, and no modernising of code you are not otherwise changing.
- Say which branch the change targets and whether it needs a backport or forward-port. All work targets `master`.

## Stop and ask

Ask on the GitHub issue before you change public API, plugin parameters or their defaults, or user-visible behaviour, add a dependency, or raise the Java or Maven level.

## Tests

- Cover new behaviour with a unit test first. Add an integration test only when the behaviour needs a real build to show, such as plugin execution, dependency resolution or generated output.
- A bug fix carries a test that fails without the fix; check that it does.
- Unit tests use JUnit 5 with JUnit assertions and, for text output, `TextAssertions` from `versions-test`. Mojo tests use `@ProjectMojoTest` and a `ProjectMojos` parameter, whose `lookup(goal, pomDir)` builds the project from the test POM as a real build does; `ItRepository` offers the versions in `src/it-repo`. Tests resolve from that mocked repository, never from real-world artifacts.

## Compatibility

- Java: main code compiles for Java 8, tests too. Use the newest language features and APIs that level allows, and nothing above it. On Java 8 that means lambdas, streams, `Optional` and try-with-resources, and no `var`, `List.of`, `String.isBlank`, records or text blocks.
- Maven: compiles against the Maven 3.9.x and Resolver 1.9.x line (`mavenVersion` in the root POM; Dependabot ignores 3.10 and 2.x) so that it keeps running on Maven 3.9.0; CI also runs it on Maven 3.10 and 4.
- Main code uses the Java 8 API only; animal-sniffer checks it against the `java18` signature.
- Protected methods of the mojo base classes, such as `AbstractVersionsUpdaterMojo`, are API for subclasses in other plugins: deprecate them, remove them only in a major version.

## Security

Never describe a vulnerability in a public issue, pull request or commit. Report it privately through the repository's Security tab, as the [MojoHaus security policy](https://github.com/mojohaus/.github/blob/master/SECURITY.md) describes.

## Pull requests and issues

- Fill the pull request template truthfully, including what you did not run. Link the GitHub issue the change fixes (`Fixes #123`), or write "none".
- The pull request title becomes the release note line, so describe the change for a user.

## Repo-specific notes

- Modules: `versions-maven-plugin` (goals, reports and their tests), `versions-common` (version lookup, rules, POM rewriting), `versions-api` (`ChangeRecorder`, `VersionChange`), `versions-model` and `versions-model-report` (edit the `.mdo` files, not generated classes), `versions-enforcer` (Enforcer rules, with their own integration tests), `versions-test` (shared test utilities; public classes need complete Javadoc or the site build fails).
- `mvn install` runs Checkstyle, Spotless and animal-sniffer; Spotless also formats Markdown, including tables. Each module's site is built from `src/site/markdown`; `.md.vm` pages go through Velocity, every other page is plain `.md`, and `site.xml` stays in sync when a page is added or removed. `versions-api/src/site/markdown` documents the extension API and `versions-enforcer/src/site/markdown/index.md` the `maxDependencyUpdates` rule and its parameters. Examples show the plugin without a version, or with `<version><!-- latest release --></version>`, and never a snapshot version unless snapshots are the subject of the page.
- Fixture POMs under `src/it`, `src/it-repo` and `src/test/resources` pin old versions on purpose, some with known vulnerabilities; do not update them, and close security-update pull requests for them. Mockito stays below 5 (JDK 8 build) and plexus-xml below 4 (Maven 4 XML API). Pull requests are squash-merged.

