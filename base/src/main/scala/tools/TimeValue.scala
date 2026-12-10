package tools

import java.time.DateTimeException

/** A java.time value read from what a page or a feed printed, which may not make one: "not a date" is an answer, not an
 *  error. Only java.time's own refusal (a DateTimeException: an unparsable text, the 31st of April, hour 25) reads as
 *  none; anything else the read throws is a bug and propagates (CLAUDE.md, "Errors are seen, calls are total"). */
object TimeValue {

  /** `read`'s value, or none when java.time refuses its input. */
  def of[A](read: => A): Option[A] = try Some(read) catch { case _: DateTimeException => None }
}
