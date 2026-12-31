package deploy

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*

/** A tiny sbt build beside the repository's own build files, run in a subprocess of its own under a bound: how a spec
 *  proves what sbt itself does with a file of `project/`. */
object TinySbtBuild {

  /** When an sbt that never boots is given up on. No measure of a boot: one took 273 s beside a loaded runner's other
   *  suites (Order independence #163), and what a spec promises is counted from the boot's end. */
  val BootSeconds = 900L

  /** How a run went; one that did not end was killed, and has no exit value to ask for. `secondsPastBoot` is none when
   *  its output never showed the boot's end. */
  final case class Run(ended: Boolean, exitValue: Int, seconds: Long, secondsPastBoot: Option[Long], output: String)

  /** Starts a build in `dir` on the repository's sbt, with copies of `files` of the repository in the same places. */
  def withRepoFiles(dir: Path, files: String*): Unit = ("project/build.properties" +: files).foreach { file =>
    Files.createDirectories(dir.resolve(file).getParent)
    Files.writeString(dir.resolve(file), RepoFile.read(file))
  }

  /** Whether a run `elapsed` seconds in, whose boot ended `bootedAt` seconds in, has had its time: `seconds` from the
   *  boot's end, however long the boot took. */
  def outOfTime(elapsed: Long, bootedAt: Option[Long], seconds: Long): Boolean =
    elapsed >= bootedAt.fold(BootSeconds)(_ + seconds)

  /** `sbt -batch <commands>` in `dir`, killed `seconds` after its output so far first satisfies `booted`. */
  def run(dir: Path, seconds: Long, booted: String => Boolean, commands: String*): Run = {
    val log     = dir.resolve("sbt.log")
    val started = System.nanoTime
    val sbt     = new ProcessBuilder(("sbt" +: "-batch" +: commands)*).directory(dir.toFile)
      .redirectErrorStream(true).redirectOutput(log.toFile).start()

    /** The output so far, decoded leniently: a read beside the writer may cut a character in two. */
    def output(): String = new String(Files.readAllBytes(log), UTF_8)

    /** Waits for the end or the bound; whether it ended, its seconds, and when its boot did. */
    @tailrec def await(bootedAt: Option[Long]): (Boolean, Long, Option[Long]) = {
      val ended   = sbt.waitFor(1, TimeUnit.SECONDS)
      val elapsed = TimeUnit.NANOSECONDS.toSeconds(System.nanoTime - started)
      val boot    = bootedAt.orElse(Option.when(booted(output()))(elapsed))
      if ended || outOfTime(elapsed, boot, seconds) then (ended, elapsed, boot) else await(boot)
    }

    val (ended, took, bootedAt) = await(None)
    if !ended then { sbt.descendants.iterator.asScala.foreach(_.destroyForcibly); sbt.destroyForcibly().waitFor() }
    Run(ended, sbt.exitValue, took, bootedAt.map(took - _), output())
  }
}
