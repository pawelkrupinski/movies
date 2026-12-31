package deploy

import java.nio.file.{Files, Path}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ScratchDirectories

/**
 * sbt says where a setting of build.sbt is defined, and [[ImagePathGateSpec]] reads those lines. It reuses a definition
 * compiled before by its TEXT, so lines added above an unchanged one left it naming its old line (Main #4155, over a
 * build cache of the commit before). project/stale-definitions.sbt drops what another build.sbt compiled; this spec moves
 * a definition down in a tiny build holding that file, reloads it and asks sbt for the line.
 */
class StaleDefinitionsSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  /** From the first load's answer: the second load may take what a boot may. */
  private val SecondsPastBoot = TinySbtBuild.BootSeconds

  private val LinesAdded = 3

  private def writeTinyProject(dir: Path): Unit = {
    TinySbtBuild.withRepoFiles(dir, "project/stale-definitions.sbt")
    Files.writeString(dir.resolve("build.sbt"),
      """lazy val tiny = (project in file("."))
        |  .settings(
        |    description := "tiny",
        |    commands ++= Lines.commands)
        |""".stripMargin)
    Files.writeString(dir.resolve("project/Lines.scala"),
      s"""import sbt._
        |import sbt.internal.util.LinePosition
        |object Lines {
        |  private val where = Command.command("where") { state =>
        |    Project.extract(state).structure.settings.filter(_.key.key.label == "description").map(_.pos).foreach {
        |      case LinePosition(path, line) if path.endsWith("build.sbt") => println("description at line " + line)
        |      case _                                                      => ()
        |    }
        |    state
        |  }
        |  private val shift = Command.command("shift") { state =>
        |    val build = file("build.sbt")
        |    IO.write(build, "// a comment\\n" * $LinesAdded + IO.read(build))
        |    state
        |  }
        |  val commands = Seq(where, shift)
        |}
        |""".stripMargin)
  }

  "a definition of build.sbt that only moved" should "name the line it is on now, once the build is loaded again" in {
    val dir = tempDirectory("stale-definitions")
    writeTinyProject(dir)
    val run = TinySbtBuild.run(dir, SecondsPastBoot, _.contains("description at line"), "where", "shift", "reload", "where")
    withClue(s"sbt ran ${run.seconds} s; its output:\n${run.output}\n") {
      run.ended shouldBe true
      run.exitValue shouldBe 0
      "description at line (\\d+)".r.findAllMatchIn(run.output).map(_.group(1).toInt).toList shouldBe List(3, 3 + LinesAdded)
    }
  }
}
