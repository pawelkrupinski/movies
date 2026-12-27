package services.enrichment.scraping

import tools.Spaces.trimmed
import _root_.tools.WireReads.{lenient, lenientSeq, trimmedText}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The `Movie` node of a page's JSON-LD, as the page publishes it: every field optional (an absent, null or mistyped one is
 *  unknown, see [[tools.WireReads]]). [[JsonLdAggregateRating.JsonLd]] reads the film's name, duration, date and credits from it. */
object JsonLdMovieWire {

  /** One credit: a `Person` node's `name`, or a bare name. */
  final case class Person(name: Option[String])

  /** The node: `name` and `duration` trimmed (blank is unknown), `datePublished` as written, the credits as the node lists them. */
  final case class Movie(name: Option[String], duration: Option[String], datePublished: Option[String], director: Seq[Person], actor: Seq[Person]) {
    /** The credited directors' names, trimmed, blank ones dropped, in the node's order. */
    def directors: Seq[String] = named(director)
    /** The credited actors' names, trimmed, blank ones dropped, in the node's order. */
    def actors: Seq[String] = named(actor)
    private def named(credits: Seq[Person]): Seq[String] = credits.flatMap(_.name).map(_.trimmed).filter(_.nonEmpty)
  }

  given Reads[Person] =
    Reads.StringReads.map(text => Person(Some(text)))
      .orElse(lenient[String]("name").map(Person.apply))
      .orElse(Reads.pure(Person(None)))

  /** A credit field: an array of credits, or one credit; none when the node has no such field. */
  private def credits(field: String): Reads[Seq[Person]] =
    (__ \ field).readNullable(using lenientSeq[Person].orElse(summon[Reads[Person]].map(Seq(_)))).map(_.getOrElse(Nil)).orElse(Reads.pure(Nil))

  given Reads[Movie] =
    (trimmedText("name") and trimmedText("duration") and lenient[String]("datePublished") and credits("director") and credits("actor"))(Movie.apply)
}
