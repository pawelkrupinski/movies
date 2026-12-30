// THE STRYKER4S FORK'S TEST RUNNER, FOR THE MUTATION RUNS ONLY (plugins.sbt beside this file says when it is laid in):
// sbt-stryker4s adds stryker4s-testrunner at its own version, which only bitcashier's GitHub Packages serve.
ThisBuild / resolvers += "stryker4s-fork" at "https://maven.pkg.github.com/bitcashier/stryker4s"
ThisBuild / credentials += Credentials("GitHub Package Registry", "maven.pkg.github.com", "token", sys.env.getOrElse("STRYKER4S_PACKAGES_TOKEN", sys.error("STRYKER4S_PACKAGES_TOKEN is not set: stryker4s-testrunner comes from GitHub Packages")))
// The log calls mutation ignores are set by scripts/mutation_check.py (IGNORED_LOG_CALLS), on every run, local or CI.
