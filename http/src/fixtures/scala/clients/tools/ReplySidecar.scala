package clients.tools

import tools.{AtomicFiles, HttpReply}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.util.Try

/**
 * What a recorded reply said beside its body: its content type and the URL it was finally served from.
 *
 * A recorded response is the body alone, in a file named for its request; a reply that also carried a content type or a
 * redirect's target keeps them in a `.reply` file next to it, two lines (content type, final URL; a line is empty when
 * the reply had none). A body with no such file -- every response recorded before replies kept them -- is a reply of its
 * body alone, as it always was, so no recorded tree changes and none needs re-recording.
 *
 * Written by [[RecordingHttpFetch]], read by [[FakeHttpFetch]] and the shelf fallback that restores a recording.
 */
object ReplySidecar {
  val Extension = ".reply"

  private def sidecarOf(file: Path): Path = file.resolveSibling(file.getFileName.toString + Extension)

  /** Keeps `reply`'s details beside `file`, or -- when it has none -- removes the ones an earlier answer left, so a
   *  rewritten body never wears the previous one's content type. */
  def write(file: Path, reply: HttpReply): Unit =
    if reply.contentType.isEmpty && reply.finalUrl.isEmpty then forget(file)
    else AtomicFiles.write(sidecarOf(file), s"${reply.contentType.getOrElse("")}\n${reply.finalUrl.getOrElse("")}".getBytes(StandardCharsets.UTF_8))

  /** Removes the details beside `file`: its body was rewritten by an answer that carries none. */
  def forget(file: Path): Unit = { val _ = Try(Files.deleteIfExists(sidecarOf(file))); () }

  /** Carries the details beside `file` to where its body was renamed (`RecordingHttpFetch` makes room for a directory). */
  def move(file: Path, to: Path): Unit = {
    val _ = Try(Files.move(sidecarOf(file), sidecarOf(to), java.nio.file.StandardCopyOption.REPLACE_EXISTING)); ()
  }

  /** The reply recorded at `file` with `body`: its details when it kept any. */
  def read(file: Path, body: String): HttpReply =
    Try(new String(Files.readAllBytes(sidecarOf(file)), StandardCharsets.UTF_8).split("\n", -1).toList).toOption match {
      case Some(contentType :: finalUrl :: Nil) => HttpReply(body, present(contentType), finalUrl = present(finalUrl))
      case _                                    => HttpReply(body)
    }

  private def present(line: String): Option[String] = Option.when(line.nonEmpty)(line)
}
