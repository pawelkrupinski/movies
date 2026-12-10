package tools

import java.io.IOException

/** A read of the file system that may not be there to read: an absent, unreadable or vanished file is an answer
 *  (`none`), not an error. Only the JDK's own I/O refusal (an `IOException`, `NoSuchFileException` and the like) reads as
 *  none; anything else the read throws is a bug and propagates (CLAUDE.md, "Errors are seen, calls are total"). */
object FileRead {

  /** `read`'s value, or none when the file system refuses it (a null result is none too). */
  def of[A](read: => A): Option[A] = try Option(read) catch { case _: IOException => None }
}
