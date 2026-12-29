// THE STRYKER4S FORK, FOR THE MUTATION RUNS ONLY (.github/workflows/code-reports.yml copies this file over
// project/stryker4s.sbt, and resolvers.sbt beside build.sbt, in its mutation job alone): sbt-stryker4s
// 1.1.2-bitcashier.12 from bitcashier's GitHub Packages, which fixes what upstream 1.1.2 could not run here (warnings
// failing the mutated compile, "Method too large" from switches in <clinit>, failing initial tests unnamed, rollback of a
// whole switch, Test/envVars and Tests.Setup/Cleanup ignored, inline defs mutated) and, since .8, runs a mutant's covering
// test files killer-first (the previous report's killer, scripts/mutation-report --previous-report; then this run's
// kills; then the cheapest), the second initial run over the covering files only, and, since .9, offers an opt-in method
// level (`strykerMutationLevel := "method"`, scripts/mutation-report --level method: one mutant a method, its body a
// default of its result type), a first pass reported apart and never gated; the weekly run stays at the operator level; since .12 every run writes
// target/stryker4s-report/mutant-timings.tsv (each tested mutant's time, for measuring a per-mutant timeout) and perTest coverage runs each test alone. Its per-mutant `timeout-scope` stays
// off (the global default): elsewhere it turned Killed mutants whose tests wait on concurrent work into Timeouts. The normal build, the pre-push hook and
// every other workflow keep upstream 1.1.2 and never need the token. Locally (`publishLocal` in ~/.ivy2/local) set
// STRYKER4S_PACKAGES_TOKEN to any value.
resolvers += "stryker4s-fork" at "https://maven.pkg.github.com/bitcashier/stryker4s"
credentials += Credentials("GitHub Package Registry", "maven.pkg.github.com", "token", sys.env.getOrElse("STRYKER4S_PACKAGES_TOKEN", sys.error("STRYKER4S_PACKAGES_TOKEN is not set: sbt-stryker4s comes from GitHub Packages")))
addSbtPlugin("io.stryker-mutator" % "sbt-stryker4s" % "1.1.2-bitcashier.12")
