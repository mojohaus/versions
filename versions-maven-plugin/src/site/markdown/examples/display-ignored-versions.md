<!---
Copyright MojoHaus and Contributors

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing,
software distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Checking for artifacts used in an ignored version

The [version rules](../version-rules.html) keep the update goals from proposing an ignored version, but they do not
look at the version a project already uses. When a released version is found broken and added to the rules, the
projects that had already moved to it are not reported: `display-dependency-updates` says nothing about them.

The `display-ignored-versions` goal checks the versions the project uses against the same rules:

* the resolved dependencies, transitive ones included, with the path that brings each of them in,
* the parent projects,
* the build plugins, their dependencies, and the build extensions.

It reads the rules from the same parameters as the other goals: `rulesUri`, `ruleSet`, `ignoredVersions` and the
Dependabot configuration.

```sh
mvn versions:display-ignored-versions -Dmaven.version.rules=https://example.com/rules.xml
```

With a rule that ignores `1.0` of `com.example:api`, the output looks like this:

```log
[INFO] --- versions:display-ignored-versions (default-cli) @ my-app ---
[INFO] The following artifacts are used in a version that the version rules ignore:
[INFO]   dependency com.example:api:1.0 via com.example:client:jar:2.3 (ignored by 1.0 (exact))
```

Set `failOnIgnoredVersions` to make the build fail when the project uses any of them, for example in a CI job:

```sh
mvn versions:display-ignored-versions -Dversions.failOnIgnoredVersions=true
```

