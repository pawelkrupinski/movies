package tools

import org.bson.BsonInvalidOperationException

/** A stored field read as the type the code asks for, where a field of another type reads as absent: a row written by an
 *  older shape, or by hand, must not fail the page. Only the driver's own type refusals read as none (a `ClassCastException`
 *  from `Document.getBoolean` / `getList`, a `BsonInvalidOperationException` from `asNumber`), and a null reads as none;
 *  anything else the read throws is a bug and propagates (CLAUDE.md, "Errors are seen, calls are total"). */
object BsonField {

  def of[A](read: => A): Option[A] =
    try Option(read) catch { case _: ClassCastException | _: BsonInvalidOperationException => None }
}
