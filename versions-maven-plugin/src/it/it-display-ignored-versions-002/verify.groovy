def log = new File(basedir, "build.log").getText("UTF-8")
def withDependencies = "of plugin localhost:dummy-plugin-with-dependencies"
// brought in by the POM of the plugin, transitively and with a classifier
assert log.contains("dependency localhost:dummy-api:1.0 ${withDependencies} via localhost:dummy-depends-on-api:jar:1.0 (ignored by 1.0 (exact))")
assert log.contains("dependency localhost:dummy-api:jar:natives:1.0 ${withDependencies} (ignored by 1.0 (exact))")
// the test dependency of the plugin is not part of its runtime
assert !log.contains("dummy-api:1.1")
// a fixed version and a range that selects the same version
assert log.contains("dependency localhost:dummy-impl:1.1 ${withDependencies} (ignored by 1.1 (exact))")
assert log.contains("dependency localhost:dummy-impl:1.1 of plugin localhost:dummy-plugin-without-dependencies (ignored by 1.1 (exact))")
assert log.contains("The project uses 4 artifact(s) in a version that the version rules ignore")
