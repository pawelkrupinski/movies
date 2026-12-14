package services.review

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shapes the review code reads, apart from the domain: the answer the review page posts, an export of the
 *  hand-built review pages, and TMDB's movie answer. Every field is lenient as [[WireReads]] says (absent, null or
 *  mistyped reads as none), as the lookups they replaced were; the readers that map them still refuse what the old
 *  code refused. A list of objects reads as a whole: one element that is no object leaves the list empty. */
private[review] object ReviewWire {

  private def objectsOnly[A](fields: Reads[A]): Reads[A] = Reads.JsObjectReads.andThen(fields)
  private def objectList[A: Reads](name: String): Reads[Seq[A]] = WireReads.lenient[Seq[A]](name).map(_.getOrElse(Nil))
  private def strings(name: String): Reads[Seq[String]] = WireReads.lenient[Seq[String]](name).map(_.getOrElse(Nil))

  /** A number that may ride as a JSON number or as a numeric string (trimmed): a number wins. */
  private def numberOrText(number: Reads[Option[Int]], text: Reads[Option[String]]): Reads[Option[Int]] =
    (number and text)((n, t) => n.orElse(t.flatMap(_.toIntOption)))
  private def intOrText(name: String): Reads[Option[Int]] = numberOrText(WireReads.lenient[Int](name), WireReads.trimmedText(name))
  private def intOrTextAt(path: JsPath): Reads[Option[Int]] = numberOrText(WireReads.lenientAt[Int](path), WireReads.trimmedTextAt(path))

  // ---- the answer a review page posts -------------------------------------------------------------------------

  /** A film the card names: its `ref`, and what it says of it. */
  final case class AnswerFilm(ref: Option[String], title: Option[String], year: Option[Int], directors: Seq[String])
  /** One listing of a card's cluster, at every venue that lists it. */
  final case class AnswerListing(venues: Seq[String], rawTitle: Option[String], page: Option[String], year: Option[Int], directors: Seq[String])
  /** The card the page posts back ([[ReviewCard.payload]]). */
  final case class AnswerCard(cluster: Option[String], country: Option[String], page: Option[String], title: Option[String],
                              listings: Seq[AnswerListing], shown: Option[AnswerFilm], films: Seq[AnswerFilm])
  /** The posted answer: its card (none only when the key is absent), the verdict and the pasted `ref`. */
  final case class AnswerBody(card: Option[AnswerCard], verdict: Option[String], ref: Option[String])

  given Reads[AnswerFilm] = (WireReads.trimmedText("ref") and WireReads.trimmedText("title") and WireReads.lenient[Int]("year") and
    strings("directors"))(AnswerFilm.apply)
  given Reads[AnswerListing] = objectsOnly((strings("venues") and WireReads.trimmedText("rawTitle") and WireReads.trimmedText("page") and
    WireReads.lenient[Int]("year") and strings("directors"))(AnswerListing.apply))
  private val answerFilmOfObject: Reads[AnswerFilm] = objectsOnly(summon[Reads[AnswerFilm]])
  given Reads[AnswerCard] = (WireReads.trimmedText("clusterId") and WireReads.trimmedText("country") and WireReads.trimmedText("page") and
    WireReads.trimmedText("title") and objectList[AnswerListing]("listings") and WireReads.lenient[AnswerFilm]("shown") and
    WireReads.lenient[Seq[AnswerFilm]]("films")(using Reads.seq(using answerFilmOfObject)).map(_.getOrElse(Nil)))(AnswerCard.apply)
  given Reads[AnswerBody] = (WireReads.present("card").map(_.map(_.as[AnswerCard])) and WireReads.trimmedText("verdict") and
    WireReads.trimmedText("ref"))(AnswerBody.apply)

  // ---- an export of the hand-built review pages ----------------------------------------------------------------

  /** A film object of the export (`labelledFilm`, `matchedFilm`, a `modelCandidates` entry). */
  final case class ImportFilm(ref: Option[String], tmdb: Option[Int], imdb: Option[String], title: Option[String], year: Option[Int], directors: Seq[String])
  /** One venue's member of the item, with the facts the venue states. */
  final case class ImportMember(venue: Option[String], page: Option[String], year: Option[Int], directors: Seq[String])
  /** One answered item of the export. */
  final case class ImportItem(page: Option[String], verdict: Option[String], title: Option[String], country: Option[String], ref: Option[String],
                              tmdb: Option[Int], legacyItem: Option[String], at: Option[String], members: Seq[ImportMember],
                              candidates: Seq[ImportFilm], labelledFilm: Option[ImportFilm], matchedFilm: Option[ImportFilm])

  given Reads[ImportFilm] = (WireReads.trimmedText("ref") and intOrText("tmdb") and WireReads.trimmedText("imdb") and
    WireReads.trimmedText("title") and intOrText("year") and strings("directors"))(ImportFilm.apply)
  given Reads[ImportMember] = objectsOnly((WireReads.trimmedText("venue") and WireReads.trimmedText("page") and
    intOrTextAt(__ \ "venueFacts" \ "year") and
    WireReads.lenientAt[Seq[String]](__ \ "venueFacts" \ "directors").map(_.getOrElse(Nil)))(ImportMember.apply))
  private val importFilmOfObject: Reads[ImportFilm] = objectsOnly(summon[Reads[ImportFilm]])
  given Reads[ImportItem] = objectsOnly((WireReads.trimmedText("page") and WireReads.trimmedText("verdict") and WireReads.trimmedText("title") and
    WireReads.trimmedText("country") and WireReads.trimmedText("ref") and intOrText("tmdb") and WireReads.trimmedText("itemId") and
    WireReads.trimmedText("at") and objectList[ImportMember]("members") and
    WireReads.lenient[Seq[ImportFilm]]("modelCandidates")(using Reads.seq(using importFilmOfObject)).map(_.getOrElse(Nil)) and
    WireReads.lenient[ImportFilm]("labelledFilm") and WireReads.lenient[ImportFilm]("matchedFilm"))(ImportItem.apply))

  // ---- TMDB's movie answer -------------------------------------------------------------------------------------

  /** What TMDB's `/movie/<id>` answer says of the film: its title, release date and poster path. */
  final case class TmdbMovie(title: Option[String], releaseDate: Option[String], posterPath: Option[String])

  given Reads[TmdbMovie] = (WireReads.lenient[String]("title") and WireReads.lenient[String]("release_date") and
    WireReads.lenient[String]("poster_path"))(TmdbMovie.apply)
}
