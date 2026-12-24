def log = new File(basedir, "build.log").getText("UTF-8")
// only that build is ignored: the snapshots of the project and of the plugin are checked in the build that the
// repository metadata selects, although only the POMs are collected
def found = "localhost:dummy-timestamped-snapshot:1.0-20250101.120000-1"
def rule = "(ignored by 1.0-20250101.120000-1 (exact))"
assert log.contains("dependency ${found} ${rule}")
assert log.contains("dependency ${found} of plugin localhost:dummy-plugin-without-dependencies ${rule}")
assert log.contains("The project uses 2 artifact(s) in a version that the version rules ignore")
