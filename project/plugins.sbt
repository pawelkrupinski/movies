addSbtPlugin("org.playframework" % "sbt-plugin" % "3.0.12")
addSbtPlugin("com.github.sbt" % "sbt-digest" % "2.1.0")
addSbtPlugin("com.github.sbt" % "sbt-native-packager" % "1.13.0")
// THE QUALITY COMPILE's warts (project/LintCompile.scala: `sbt Lint/compile`); off in every normal compile
addSbtPlugin("org.wartremover" % "sbt-wartremover" % "3.6.3")
