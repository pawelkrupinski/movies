// sbt-stryker4s, upstream, in a file of its own (scripts/mutation-check; project/refactor-tools.sbt says how the
// refactoring tools' plugins stay off the normal build): the weekly mutation reports lay the fork over this file
// (.github/stryker4s-fork/plugins.sbt), so only they need its GitHub Packages token.
addSbtPlugin("io.stryker-mutator" % "sbt-stryker4s" % "1.1.2+21-20905972+20261225-2308-SNAPSHOT")
