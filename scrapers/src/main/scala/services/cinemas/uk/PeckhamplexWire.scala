package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{entries, lenient}

/** The wire shape of Peckhamplex's `/api/v1/film/by/dates` answer: an object of day headings, each day an object of arrays of sessions
 *  (a body or a day of another shape fails; a session of any shape decodes, its unknown fields absent). */
object PeckhamplexWire {

  /** A session: its title, its time ("14:50"), its checkout link and the screening flags (false when absent or no boolean). */
  final case class Session(title: Option[String], time: Option[String], url: Option[String], autism: Boolean, hoh: Boolean, wwb: Boolean)

  /** A day's sessions as the day decoded; a day is read only when the day is within the horizon, so a malformed one is a failure kept until then. */
  final case class Day(sessions: JsResult[Seq[Session]])

  final case class Answer(days: Seq[(String, Day)])

  private def flag(name: String): Reads[Boolean] = lenient[Boolean](name).map(_.contains(true))

  private given Reads[Session] =
    (lenient[String]("title") and lenient[String]("time") and lenient[String]("url") and flag("autism") and flag("hoh") and flag("wwb"))(Session.apply)

  /** Any value decodes to a day; its sessions are the success or the failure of reading it as an object of arrays of sessions. */
  private given Reads[Day] = Reads(day =>
    JsSuccess(Day(day.validate[JsObject].flatMap(sessions => JsArray(sessions.values.toSeq).validate[Seq[Seq[Session]]].map(_.flatten)))))

  given Reads[Answer] = entries[Day].map(Answer(_))
}
