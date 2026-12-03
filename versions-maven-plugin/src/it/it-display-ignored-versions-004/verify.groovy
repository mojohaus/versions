def log = new File(basedir, "build.log").getText("UTF-8")
def owner = "of plugin localhost:dummy-plugin-with-maven-dependencies"
// Maven supplies its own maven-plugin-api and slf4j-api to the plugin, whatever version its POM asks for
assert !log.contains("dependency org.apache.maven:maven-plugin-api")
assert !log.contains("dependency org.slf4j:slf4j-api")
// but not the dependencies they bring in
assert log.contains("dependency org.codehaus.plexus:plexus-utils:2.0.4 ${owner}"
        + " via org.apache.maven:maven-plugin-api:jar:3.0 -> org.apache.maven:maven-model:jar:3.0 (ignored by 2.0.4 (exact))")
assert log.contains("The project uses 1 artifact(s) in a version that the version rules ignore")
