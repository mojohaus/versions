def log = new File(basedir, "build.log").getText("UTF-8")
assert log.contains("parent localhost:dummy-parent2:1.0 (ignored by [1.0,2.0) (range))")
assert log.contains("dependency localhost:dummy-api:1.0 via localhost:dummy-depends-on-api:jar:1.0 (ignored by 1.0 (exact))")
// only the report line: Maven 4 also logs "Reading file model from localhost:dummy-impl:1.0" with -X
assert !log.contains("dependency localhost:dummy-impl")
assert log.contains("The project uses 2 artifact(s) in a version that the version rules ignore")
