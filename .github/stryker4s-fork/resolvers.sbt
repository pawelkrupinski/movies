// THE STRYKER4S FORK'S TEST RUNNER, FOR THE MUTATION RUNS ONLY (plugins.sbt beside this file says when it is laid in):
// sbt-stryker4s adds stryker4s-testrunner at its own version, which only bitcashier's GitHub Packages serve.
ThisBuild / resolvers += "stryker4s-fork" at "https://maven.pkg.github.com/bitcashier/stryker4s"
ThisBuild / credentials += Credentials("GitHub Package Registry", "maven.pkg.github.com", "token", sys.env.getOrElse("STRYKER4S_PACKAGES_TOKEN", sys.error("STRYKER4S_PACKAGES_TOKEN is not set: stryker4s-testrunner comes from GitHub Packages")))
// Mutants inside a log call at ANY level are reported Ignored (the owner, 2026-12-27: "don't test logs, exempt them from all stats";
// it widened 2026-12-26's below-ERROR rule): the fork matches a call by METHOD NAME alone, whatever it is called on, so no
// production method of ours is named trace, debug, info, warn or error (a test holds it). The list REPLACES the fork's default
// (quote, run, query, querySchema: Quill's macros, which movies does not use).
ThisBuild / strykerMacroCalls := Seq("trace", "debug", "info", "warn", "error")
