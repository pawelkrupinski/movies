package deploy

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ScratchDirectories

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
 * CI runner (Main #3435) and is no part of what the watchdog promises. The subprocess's kill is that bound past the
 * longest boot, not a flat 150 s: beside the worker build's own compile, the tiny sbt was still compiling at 114 s, its
 * fork died about 30 s before the old kill, inside the watchdog's grace, and the spec called it a hang (Main #3905).
 */
class ForkDeathSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  /** At most [[ForkDeathWatchdog]]'s grace and one poll after the fork's death, plus sbt's exit. */
  private val SecondsFromDeath = 60L

  /** sbt's cold boot up to the fork's start, on a CI runner busy with the build around it (114+ s in Main #3905). */
  private val BootSeconds = 240L

  /** The ScalaTest jars this spec runs on, handed to the tiny project as unmanaged jars: a managed `scalatest` would be
   *  fetched from Maven Central on every CI run, as the build resolves `scalatest_3` only at scalatestplus-play's
   *  3.2.17 and CI's dependency cache holds no other (Main #3442: a 429 on `scalatest_3-3.2.20.pom`). */
  private val scalatestJars: Seq[String] =
    Seq(classOf[AnyFlatSpec], classOf[org.scalatest.Suite], classOf[org.scalatest.compatible.Assertion],
      classOf[org.scalactic.Prettifier], classOf[scala.xml.Elem])
      .map(marker => Path.of(marker.getProtectionDomain.getCodeSource.getLocation.toURI).toString)
      .distinct

  private def writeTinyProject(dir: Path, deathStamp: Path): Unit = {
    Files.createDirectories(dir.resolve("project"))
    Files.createDirectories(dir.resolve("specs"))
    Files.writeString(dir.resolve("project/build.properties"), RepoFile.read("project/build.properties"))
    Seq("ForkedTests", "ForkDeathWatchdog").foreach(name => Files.writeString(dir.resolve(s"project/$name.scala"), RepoFile.read(s"project/$name.scala")))
    Files.writeString(dir.resolve("build.sbt"),
      s"""name := "tiny"
        |scalaVersion := "3.10.1"
        |Test / unmanagedJars ++= Seq(${scalatestJars.map(jar => "\"" + jar + "\"").mkString(", ")}).map(file).classpath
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
    val dir = tempDirectory("fork-death")
    val deathStamp = dir.resolve("fork-filling-since")
    writeTinyProject(dir, deathStamp)
    val log     = dir.resolve("sbt.log")
    val started = System.nanoTime
    val sbt     = new ProcessBuilder("sbt", "-batch", "test").directory(dir.toFile).redirectErrorStream(true).redirectOutput(log.toFile).start()
    val ended   = sbt.waitFor(BootSeconds + SecondsFromDeath, TimeUnit.SECONDS)
    val exitedAt = System.currentTimeMillis
    val seconds = TimeUnit.NANOSECONDS.toSeconds(System.nanoTime - started)
    if (!ended) { sbt.descendants.iterator.asScala.foreach(_.destroyForcibly); sbt.destroyForcibly }
    val output = Files.readString(log)
    val sinceDeath = Option.when(Files.exists(deathStamp))(TimeUnit.MILLISECONDS.toSeconds(exitedAt - Files.readString(deathStamp).trim.toLong))
    val death      = sinceDeath.fold("its fork never started")(s => s"its fork died $s s before")
    withClue(s"hung for $seconds s ($death); sbt's output:\n$output\n")(ended shouldBe true)
    withClue(s"output:\n$output\n") {
      sbt.exitValue should not be 0
      output should include regex "forked test JVM of \\S+/test exited without finishing its run"
      sinceDeath.getOrElse(Long.MaxValue) should be < SecondsFromDeath
    }
  }
}
