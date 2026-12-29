package deploy

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

/** A tiny sbt build beside the repository's own build files, run in a subprocess of its own under a bound: how a spec
 *  proves what sbt itself does with a file of `project/`. */
object TinySbtBuild {

  /** sbt's cold boot, on a CI runner busy with the build around it (114+ s in Main #3905). */
  private val BootSeconds = 240L

  /** How a run went; one that did not end was killed, and has no exit value to ask for. */
  final case class Run(ended: Boolean, exitValue: Int, endedAtMillis: Long, seconds: Long, output: String)

  /** Starts a build in `dir` on the repository's sbt, with copies of `files` of the repository in the same places. */
  def withRepoFiles(dir: Path, files: String*): Unit = ("project/build.properties" +: files).foreach { file =>
    Files.createDirectories(dir.resolve(file).getParent)
    Files.writeString(dir.resolve(file), RepoFile.read(file))
  }

  /** `sbt -batch <commands>` in `dir`, killed `seconds` past the longest boot. */
  def run(dir: Path, seconds: Long, commands: String*): Run = {
    val log     = dir.resolve("sbt.log")
    val started = System.nanoTime
    val sbt     = new ProcessBuilder(("sbt" +: "-batch" +: commands)*).directory(dir.toFile)
      .redirectErrorStream(true).redirectOutput(log.toFile).start()
    val ended   = sbt.waitFor(BootSeconds + seconds, TimeUnit.SECONDS)
    val endedAt = System.currentTimeMillis
    val took    = TimeUnit.NANOSECONDS.toSeconds(System.nanoTime - started)
    if !ended then { sbt.descendants.iterator.asScala.foreach(_.destroyForcibly); sbt.destroyForcibly().waitFor() }
    Run(ended, sbt.exitValue, endedAt, took, Files.readString(log))
  }
}
