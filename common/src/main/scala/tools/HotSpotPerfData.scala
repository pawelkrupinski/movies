package tools

import scala.util.Using
import java.io.IOException
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardOpenOption}
import java.nio.{ByteOrder, MappedByteBuffer}

/** This JVM's HotSpot perf data — the shared-memory counters `jstat` reads (`hsperfdata_<user>/<pid>`),
 *  mapped once and read live. Some counters exist nowhere else: how many classes came from the AOT
 *  cache (`java.cls.sharedLoadedClasses`) has no JMX bean.
 *
 *  The layout is HotSpot's `PerfDataPrologue` followed by `PerfDataEntry` records; only scalar long
 *  counters are read. */
final class HotSpotPerfData private (buffer: MappedByteBuffer) {
  import HotSpotPerfData.*

  private val longs: Map[String, Int] = {
    val entries = buffer.getInt(EntryOffsetAt)
    val count   = buffer.getInt(EntryCountAt)
    Iterator.iterate(entries)(at => at + buffer.getInt(at)).take(count).flatMap { at =>
      val isScalarLong = buffer.get(at + DataTypeAt) == 'J'.toByte && buffer.getInt(at + VectorLengthAt) == 0
      Option.when(isScalarLong)(nameAt(at + buffer.getInt(at + NameOffsetAt)) -> (at + buffer.getInt(at + DataOffsetAt)))
    }.toMap
  }

  /** The counter's current value, or None when this JVM has no such scalar counter. */
  def long(name: String): Option[Long] = longs.get(name).map(buffer.getLong)

  private def nameAt(at: Int): String = {
    val end = Iterator.range(at, buffer.limit()).find(buffer.get(_) == 0)
      .getOrElse(throw new IllegalStateException(s"perf data name at $at is unterminated"))
    val bytes = new Array[Byte](end - at)
    buffer.get(at, bytes)
    new String(bytes, StandardCharsets.US_ASCII)
  }
}

object HotSpotPerfData extends play.api.Logging {
  private val Magic          = 0xcafec0c0
  private val ByteOrderAt    = 4
  private val EntryOffsetAt  = 24
  private val EntryCountAt   = 28
  private val NameOffsetAt   = 4
  private val VectorLengthAt = 8
  private val DataTypeAt     = 12
  private val DataOffsetAt   = 16

  /** This JVM's perf data, where HotSpot writes it: `/tmp` on Linux, the per-user temp directory on macOS. HotSpot
   *  picks that directory itself and ignores `-Djava.io.tmpdir` and `$TMPDIR`, so a JVM started with another temp
   *  directory (the test forks, the sbt server) still has its perf data at the OS's one. None when the JVM keeps
   *  none (`-XX:-UsePerfData`) or the file is unreadable. */
  def own(): Option[HotSpotPerfData] = {
    val process = ProcessHandle.current()
    val user    = process.info().user().orElse("")
    candidateDirectories()
      .map(_.resolve(s"hsperfdata_$user").resolve(process.pid.toString))
      .find(Files.isReadable(_))
      .flatMap(open)
  }

  /** `/tmp`, this JVM's `java.io.tmpdir` (the macOS default is the per-user directory) and, where the OS has one, the per-user
   *  directory it reports (`getconf DARWIN_USER_TEMP_DIR`) for when `java.io.tmpdir` was overridden. */
  private def candidateDirectories(): Seq[Path] = {
    val tempDir = try Some { val probe = Files.createTempFile("hsperf", ""); try probe.getParent finally Files.delete(probe) } catch { case _: IOException => None }
    val perUser = macUserTempDir()
    perUser.left.foreach(logger.debug(_))
    (Paths.get("/tmp") +: (tempDir.toSeq ++ perUser.toOption.toSeq)).distinct
  }

  /** The OS's per-user temp directory, or why there is none: Linux's getconf exits non-zero, and a machine may have no getconf. */
  private def macUserTempDir(): Either[String, Path] = getconf("getconf", "DARWIN_USER_TEMP_DIR").flatMap(perUserDirectory.tupled)

  /** Pure: getconf's exit code and output as the directory, or the reason it gave none. */
  private[tools] def perUserDirectory(exitCode: Int, output: String): Either[String, Path] =
    Either.cond(exitCode == 0 && output.nonEmpty, Paths.get(output), s"getconf DARWIN_USER_TEMP_DIR exited $exitCode: no per-user temp directory")

  /** The leaf: runs `<program> <variable>` (`getconf`); its exit code and trimmed output, or why it could not run. */
  private[tools] def getconf(program: String, variable: String): Either[String, (Int, String)] =
    try {
      val process = new ProcessBuilder(program, variable).redirectErrorStream(true).start()
      val output  = Using.resource(process)(running => new String(running.getInputStream.readAllBytes(), StandardCharsets.UTF_8).trim)(using _.destroy())
      Right((process.waitFor(), output))
    } catch { case e: IOException => Left(s"$program $variable could not run: ${e.getMessage}") }

  /** The file as perf data; none when it cannot be read or is not perf data (`require`'s IllegalArgumentException, or a counter name that never ends). */
  private[tools] def open(file: Path): Option[HotSpotPerfData] = try Some {
    val channel = FileChannel.open(file, StandardOpenOption.READ)
    val buffer  = Using.resource(channel)(open => open.map(FileChannel.MapMode.READ_ONLY, 0, open.size()))
    buffer.order(ByteOrder.BIG_ENDIAN)
    require(buffer.getInt(0) == Magic, s"$file is not HotSpot perf data")
    buffer.order(if buffer.get(ByteOrderAt) == 0 then ByteOrder.BIG_ENDIAN else ByteOrder.LITTLE_ENDIAN)
    new HotSpotPerfData(buffer)
  } catch { case _: IOException | _: IllegalArgumentException | _: IllegalStateException => None }
}
