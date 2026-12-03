def log = new File(basedir, "build.log").getText("UTF-8")
// b depends on a, and a and b have the reactor root as their parent: the build takes them from the reactor,
// not the deployed builds that the rules ignore
assert !log.contains("ignored by")
assert log.contains("The project uses no artifact in an ignored version.")
