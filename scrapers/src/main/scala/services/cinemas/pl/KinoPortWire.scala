package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, lenientSeq}

/** The wire shape of Kino Port's WordPress programme posts. The mapping to screenings is `KinoPortClient`'s. */
object KinoPortWire {

  /** One post: its `link`, `content.rendered` HTML and publication `date` ("2026-11-04T09:00:00"). */
  final case class Post(link: Option[String], rendered: Option[String], date: Option[String])

  private given Reads[Post] = (lenient[String]("link") and lenientAt[String](__ \ "content" \ "rendered") and lenient[String]("date"))(Post.apply)

  /** The answer: an array of posts, a malformed one dropped on its own; anything but an array fails. */
  val postsReads: Reads[Seq[Post]] = lenientSeq[Post]
}
