package deploy

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.jdk.CollectionConverters.*

/**
 * A forked test JVM that dies of OOM must fail the sbt command in about a minute, not hang it. ci-runner run 47674000217
 * sat 1 h 38 min after an OOM (2026-12-07): ScalaTest's listener for the fork's events waits for a reconnect from a JVM
 * that `-XX:+ExitOnOutOfMemoryError` ended (project/ForkDeathWatchdog.scala).
 *
 * The spec builds a tiny project beside the repo's own build files (the same ForkedTests settings, a 64 MB heap, one
 * test that fills it), runs `sbt -batch test` on it in a subprocess and gives it a bound, so a regression fails this
 * spec instead of hanging CI. The bound runs from the fork's death, which the test stamps as it starts filling the heap:
 * sbt's own boot before it (the project definition compiled, the dependencies resolved) took 57 s of a 108 s run on a
 * CI runner (Main #3435) and is no part of what the watchdog promises.
 */
class ForkDeathSpec extends AnyFlatSpec with Matchers {
  /** At most [[ForkDeathWatchdog]]'s grace and one poll after the fork's death, plus sbt's exit. */
  private val SecondsFromDeath = 60L

  private def writeTinyProject(dir: Path, deathStamp: Path): Unit = {
    Files.createDirectories(dir.resolve("project"))
    Files.createDirectories(dir.resolve("specs"))
    Files.writeString(dir.resolve("project/build.properties"), RepoFile.read("project/build.properties"))
    Seq("ForkedTests", "ForkDeathWatchdog").foreach(name => Files.writeString(dir.resolve(s"project/$name.scala"), RepoFile.read(s"project/$name.scala")))
    Files.writeString(dir.resolve("build.sbt"),
      """name := "tiny"
        |scalaVersion := "3.10.1"
        |libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.20" % Test
        |Test / scalaSource := baseDirectory.value / "specs"
        |ForkedTests.settings(Test, heap = "64m")
        |""".stripMargin)
    Files.writeString(dir.resolve("specs/FillsTheHeapSpec.scala"),
      s"""import org.scalatest.flatspec.AnyFlatSpec
        |class FillsTheHeapSpec extends AnyFlatSpec {
        |  "a forked test" should "run out of memory" in {
        |    java.nio.file.Files.writeString(java.nio.file.Path.of("$deathStamp"), System.currentTimeMillis.toString)
        |    val held = new java.util.ArrayList[Array[Byte]]
        |    while (true) held.add(new Array[Byte](1 << 20))
        |  }
        |}
        |""".stripMargin)
  }

  "an sbt run whose forked test JVM dies of OOM" should "fail within the bound, saying the fork died" in {
    val dir = Files.createTempDirectory("fork-death")
    val deathStamp = dir.resolve("fork-filling-since")
    writeTinyProject(dir, deathStamp)
    val log     = dir.resolve("sbt.log")
    val started = System.nanoTime
    val sbt     = new ProcessBuilder("sbt", "-batch", "test").directory(dir.toFile).redirectErrorStream(true).redirectOutput(log.toFile).start()
    val ended   = sbt.waitFor(150, TimeUnit.SECONDS)
    val exitedAt = System.currentTimeMillis
    val seconds = TimeUnit.NANOSECONDS.toSeconds(System.nanoTime - started)
    if (!ended) { sbt.descendants.iterator.asScala.foreach(_.destroyForcibly); sbt.destroyForcibly }
    val output = Files.readString(log)
    withClue(s"hung for $seconds s; sbt's output:\n$output\n")(ended shouldBe true)
    withClue(s"output:\n$output\n") {
      sbt.exitValue should not be 0
      output should include regex "forked test JVM of \\S+/test exited without finishing its run"
      Files.exists(deathStamp) shouldBe true
      TimeUnit.MILLISECONDS.toSeconds(exitedAt - Files.readString(deathStamp).trim.toLong) should be < SecondsFromDeath
    }
  }
}
