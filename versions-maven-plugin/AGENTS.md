# AGENTS.md for versions-maven-plugin

The [root AGENTS.md](../AGENTS.md) applies here too. This module has its own commands:

|                          Task                          |                      Command                      |
|--------------------------------------------------------|---------------------------------------------------|
| Install the other modules first                        | `mvn install -DskipTests -Dinvoker.skip`          |
| Run a subset of integration tests, from this directory | `mvn -P run-its verify -Dinvoker.test='it-set-*'` |

## Integration tests

- They live in `src/it`, one directory per test, and resolve from a mock repository serving `src/it-repo`. Each one is a separate Maven run of 2 to 7 seconds, so there are about 240 Maven starts per CI job.
- `-Dinvoker.test` filters the `setup-*` projects too: list the ones your tests need, such as `setup-provide-rules-in-jar` for `it-rules-via-classpath-*`.
- They run in parallel, one per CPU core, so a test must not depend on another test's output.
- The forked builds get `JAVA_TOOL_OPTIONS=-XX:TieredStopAtLevel=1 -XX:+UseSerialGC`, so every JVM prints a `Picked up JAVA_TOOL_OPTIONS` line on stderr. Maven 4.0.0-rc-7 does not start at all when that variable is set and the project has `.mvn/jvm.config`.
- Write `verify.groovy` as `assert` statements. Invoker fails a script whose last expression is anything other than `true` or `null`, so a trailing `list.each { }` fails the test; use a `for` loop.
- Restrict a test to some Maven versions with `invoker.maven.version` in `invoker.properties`.
- Prefer a unit test. Add an integration test only for what needs a real Maven build: reactor builds, parent resolution, version ranges resolved against a repository, `-f`, or plugin prerequisites read from plugin POMs.

## Documentation

- `src/site/markdown` holds the overview (`index.md`, which lists every goal), `usage.md.vm`, `faq.md`, `version-rules.md.vm` and the pages under `examples/`; add a page under `examples/` for a new behaviour that needs more than a parameter description.

