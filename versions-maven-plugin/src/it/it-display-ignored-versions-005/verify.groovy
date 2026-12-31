def log = new File(basedir, "build.log").getText("UTF-8")
def rule = "1.0-20250101.120000-1 (ignored by 1.0-20250101.120000-1 (exact))"
assert log.contains("parent localhost:dummy-timestamped-parent:${rule}")
assert log.contains("plugin localhost:dummy-timestamped-plugin:${rule}")
assert log.contains("extension localhost:dummy-timestamped-extension:${rule}")
// declared as [1.0-SNAPSHOT,1.0-SNAPSHOT]
assert log.contains("extension localhost:dummy-timestamped-range-extension:${rule}")
assert log.contains("The project uses 4 artifact(s) in a version that the version rules ignore")
