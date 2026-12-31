package deploy

import java.nio.file.{Files, Path}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ScratchDirectories

/**
 * A forked test JVM that dies of OOM must fail the sbt command in about a minute, not hang it. ci-runner run 47674000217
 * sat 1 h 38 min after an OOM (2026-12-07): ScalaTest's listener for the fork's events waits for a reconnect from a JVM
 * that `-XX:+ExitOnOutOfMemoryError` ended (project/ForkDeathWatchdog.scala).
 *
 * The spec builds a tiny project beside the repo's own build files (the same ForkedTests settings, a 64 MB heap, one
 * test that fills it), runs `sbt -batch test` on it in a subprocess and gives it a bound, so a regression fails this
 * spec instead of hanging CI. The bound, the subprocess's kill included, runs from the fork's death, which its JVM prints:
 * sbt's own boot before it (the project definition compiled, the dependencies resolved) is no part of what the watchdog
 * promises. A kill counted from sbt's start called two slow boots a hang, the fork dead 27-30 s and still inside the
 * watchdog's grace: 114+ s of boot against 150 s (Main #3905), 273 s against 300 s (Order independence #163).
 */
class ForkDeathSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  /** At most [[ForkDeathWatchdog]]'s grace and one poll after the fork's death, plus sbt's exit. */
  private val SecondsFromDeath = 60L

  /** What `-XX:+ExitOnOutOfMemoryError` prints as it ends the JVM. */
  private val ForkDied = "Terminating due to java.lang.OutOfMemoryError"

  /** The ScalaTest jars this spec runs on, handed to the tiny project as unmanaged jars: a managed `scalatest` would be
   *  fetched from Maven Central on every CI run, as the build resolves `scalatest_3` only at scalatestplus-play's
   *  3.2.17 and CI's dependency cache holds no other (Main #3442: a 429 on `scalatest_3-3.2.20.pom`). */
  private val scalatestJars: Seq[String] =
    Seq(classOf[AnyFlatSpec], classOf[org.scalatest.Suite], classOf[org.scalatest.compatible.Assertion],
      classOf[org.scalactic.Prettifier], classOf[scala.xml.Elem])
      .map(marker => Path.of(marker.getProtectionDomain.getCodeSource.getLocation.toURI).toString)
      .distinct

  private def writeTinyProject(dir: Path): Unit = {
    TinySbtBuild.withRepoFiles(dir, "project/ForkedTests.scala", "project/ForkDeathWatchdog.scala")
    Files.createDirectories(dir.resolve("specs"))
    Files.writeString(dir.resolve("build.sbt"),
      s"""name := "tiny"
        |scalaVersion := "3.10.1"
        |Test / unmanagedJars ++= Seq(${scalatestJars.map(jar => "\"" + jar + "\"").mkString(", ")}).map(file).classpath
        |Test / scalaSource := baseDirectory.value / "specs"
        |ForkedTests.settings(Test, heap = "64m")
        |""".stripMargin)
    Files.writeString(dir.resolve("specs/FillsTheHeapSpec.scala"),
      """import org.scalatest.flatspec.AnyFlatSpec
        |class FillsTheHeapSpec extends AnyFlatSpec {
        |  "a forked test" should "run out of memory" in {
        |    val held = new java.util.ArrayList[Array[Byte]]
        |    while (true) held.add(new Array[Byte](1 << 20))
        |  }
        |}
        |""".stripMargin)
  }

  "an sbt run whose forked test JVM dies of OOM" should "fail within the bound, saying the fork died" in {
    val dir = tempDirectory("fork-death")
    writeTinyProject(dir)
    val run   = TinySbtBuild.run(dir, SecondsFromDeath, _.contains(ForkDied), "test")
    val death = run.secondsPastBoot.fold("its fork never died")(s => s"its fork died $s s before")
    withClue(s"hung for ${run.seconds} s ($death); sbt's output:\n${run.output}\n")(run.ended shouldBe true)
    withClue(s"output:\n${run.output}\n") {
      run.exitValue should not be 0
      run.output should include regex "forked test JVM of \\S+/test exited without finishing its run"
      run.secondsPastBoot.getOrElse(Long.MaxValue) should be < SecondsFromDeath
    }
  }
}
