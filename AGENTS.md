# Versions

Follow the [MojoHaus guide](https://github.com/mojohaus/.github/blob/master/CONTRIBUTING.md). Report vulnerabilities privately. Keep one concern per PR. Discuss goal, parameter and default changes first. Show failing then passing regression tests.

## Compatibility

- Target Java 8 (animal-sniffer), Maven 3.9.0 and Resolver 1.9.x. Keep Maven below 3.10, Mockito below 5 and plexus-xml below 4.
- Deprecate protected mojo methods (including `AbstractVersionsUpdaterMojo`) before removal in a major release. Other plugins subclass them.
- Edit Modello `.mdo` sources in versions-model and versions-model-report. Public versions-test utilities need complete Javadoc including `@param` for the site.

## Tests

- See [plugin ITs](versions-maven-plugin/AGENTS.md) for goals and reports. versions-common handles lookup, rules and POM rewrites. Assert both intended edits and preservation of unrelated entries.
- Use `@ProjectMojoTest`, `ProjectMojos.lookup(goal, pomDir)` and `TextAssertions`. Resolve only from `ItRepository` fixtures in `src/it-repo`. Keep deliberate pins there, in `src/it` and in `src/test/resources`. Close security-update PRs for those pins.

## Documentation

- Document goals in Javadoc. Give each new `@Parameter` a description, default and `@since`.
- Document change recording (`ChangeRecorder`, `VersionChange`) under `versions-api/src/site/markdown` and `maxDependencyUpdates` in `versions-enforcer/src/site/markdown/index.md`. Enforcer has dedicated ITs.
- Preserve published pages and headings. Update `site.xml`. Reserve `.md.vm` for Velocity. Omit example versions or use `<version><!-- latest release --></version>` unless explaining snapshots. Spotless formats Markdown tables too.

