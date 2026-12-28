package services.review

import models.{ImdbId, TmdbId}
import java.time.Instant

import scala.jdk.CollectionConverters.*

import services.identity.measures.ResolverDecision

/** What a venue said about a listing, in one place it said it (its listing row, or its own film page). */
final case class VenueFacts(title: Option[String] = None, originalTitle: Option[String] = None, year: Option[Int] = None,
                            directors: Seq[String] = Nil, runtime: Option[Int] = None, cast: Seq[String] = Nil,
                            countries: Seq[String] = Nil, poster: Option[String] = None, synopsis: Option[String] = None) derives CanEqual {
  def isEmpty: Boolean = this == VenueFacts()
}

/** A listing's slot row (`movie_slots`): the venue's facts as its scrape landed them, and when the row was written. */
final case class SlotFacts(facts: VenueFacts, updatedAt: Instant)

/** A listing as its venue's last scrape (`identity_listings`) holds it: the catalogue ids the venue's
 *  feed names it by (a chain's or aggregator's own id — NOT the venue's facts), its screenings, and the poster the
 *  scrape listed it with. */
final case class ListingFeed(catalogueIds: Seq[services.identity.vocabulary.CatalogueId], screenings: Int, firstScreening: Option[String], lastScreening: Option[String],
                             poster: Option[String] = None) {
  def catalogue: String = catalogueIds.map(id => s"${id.source}=${id.id}").mkString(", ")
}

object ListingFeed {
  /** A feed whose catalogue ids are spelled however `externalIds` spells them ([[catalogueIdsOf]]). */
  def of(externalIds: org.bson.BsonValue, screenings: Int, firstScreening: Option[String], lastScreening: Option[String], poster: Option[String]): ListingFeed =
    ListingFeed(catalogueIdsOf(externalIds), screenings, firstScreening, lastScreening, poster)

  /** Catalogue ids however a document spells them: a map (`{"flicks": "29423"}`, how the scrape archive stores
   *  `externalIds`), one `{source, id}` object, a list of those or of `source:id` strings, or one such string. A value
   *  of any other shape is no id, never a failed card. */
  def catalogueIdsOf(value: org.bson.BsonValue): Seq[services.identity.vocabulary.CatalogueId] =
    Option(value).toSeq.flatMap { v =>
      if v.isArray then v.asArray.getValues.asScala.toSeq.flatMap(catalogueIdsOf)
      else if v.isDocument then documentIds(v.asDocument)
      else text(v).flatMap(fromString).toSeq
    }.distinct.sortBy(id => (id.source, id.id))

  /** One `{source, id}` object, or a map of source to id. */
  private def documentIds(d: org.bson.BsonDocument): Seq[services.identity.vocabulary.CatalogueId] =
    if d.containsKey("source") && d.containsKey("id") then
      (for  s <- text(d.get("source")); i <- text(d.get("id"))  yield services.identity.vocabulary.CatalogueId(s, i)).toSeq
    else d.asScala.toSeq.flatMap { case (source, id) => text(id).map(services.identity.vocabulary.CatalogueId(source, _)) }

  private def text(v: org.bson.BsonValue): Option[String] =
    if v.isString then Some(v.asString.getValue.trim).filter(_.nonEmpty)
    else if v.isNumber then Some(v.asNumber.longValue.toString) else None

  private def fromString(s: String): Option[services.identity.vocabulary.CatalogueId] = s.split(":", 2) match {
    case Array(source, id) if source.nonEmpty && id.nonEmpty => Some(services.identity.vocabulary.CatalogueId(source, id))
    case _                                                   => None
  }
}

/** A film as the review card shows it: the resolver's stored TMDB record (`tmdb_films`) and the corpus's (`movies` + `web_movies`, else
 *  its TMDB slot), merged by [[ReviewCardFacts.withRecords]] — never a live TMDB call. `cast` its top-billed names in billing order. */
final case class FilmCard(tmdb: TmdbId, imdb: Option[ImdbId], title: Option[String], originalTitle: Option[String],
                          year: Option[Int], directors: Seq[String], runtime: Option[Int], poster: Option[String],
                          overview: Option[String], cast: Seq[String] = Nil) {
  def facts: FilmFacts = FilmFacts(FilmRef.tmdb(tmdb), title, year, directors)
}

/** Which of the model's decisions a read returns. */
enum DecisionScope derives CanEqual {
  case Every, UnmatchedFamilies
}

/**
 * The storage seam of ONE country's review pages: the reads, and nothing about what they mean.
 * Every read is bounded by the keys it is given, or paged.
 */
trait ReviewSource {
  /** The model's decisions — only those of families holding an unmatched one for [[DecisionScope.UnmatchedFamilies]]. */
  def decisions(scope: DecisionScope): Seq[ResolverDecision]
  /** Every decision of the model. */
  final def allDecisions(): Seq[ResolverDecision] = decisions(DecisionScope.Every)
  /** The slot rows of these listings (by [[models.ListingKey.serialised]]). */
  def slots(listingKeys: Seq[String]): Map[String, SlotFacts]
  /** When each listing slot row written since `since` was written, by its serialised listing key. */
  def updatedSince(since: Instant): Map[String, Instant]
  /** The venue film pages read at these URLs (`venue_pages`). */
  def venuePages(urls: Seq[String]): Map[String, VenueFacts]
  /** Each `(venue, raw title)` as the venue's last scrape lists it. */
  def feeds(listings: Seq[(String, String)]): Map[(String, String), ListingFeed]
  /** The corpus's record of each of these TMDB films that it holds. */
  def films(tmdbIds: Seq[TmdbId]): Map[TmdbId, FilmCard]
  /** The resolver's own stored TMDB record of each of these films (`tmdb_films`) — its title, original title, year,
   *  directors, running time, IMDb id and top-billed cast, and the TMDB poster its poster evidence hashed (`identity_family_answers`); no
   *  overview — the films it weighed whether or not the corpus has them. */
  def filmRecords(tmdbIds: Seq[TmdbId]): Map[TmdbId, FilmCard]
  /** For each corpus record naming one of `refs` (by its TMDB, IMDb, Filmweb, RT or Metacritic id), every ref it names. */
  def filmLinks(refs: Seq[FilmRef]): Seq[Set[FilmRef]]
  /** The resolver's trace of each of these listings (`identity_traces`, by [[models.ListingKey.serialised]]). */
  def traces(listingKeys: Seq[String]): Map[String, services.identity.ListingTrace]
  /** What prod serves each listing as, by [[models.ListingKey.serialised]]: the TMDB film of its screening row's
   *  film (`screenings.filmId` → `movies.tmdbId`), `None` for a listing served with no TMDB film. A listing with no
   *  screening row is absent. The model's decision passes through the agreement stage and the projection on its way
   *  here, so a listing served otherwise than its cluster was decided is one the two stages disagree on. Read whole. */
  def served(): Map[String, Option[TmdbId]]
}

object ReviewSource {
  /** A country with no mirror to read: every read is empty. */
  val empty: ReviewSource = new ReviewSource {
    def decisions(scope: DecisionScope): Seq[ResolverDecision] = Nil
    def slots(listingKeys: Seq[String]): Map[String, SlotFacts] = Map.empty
    def updatedSince(since: Instant): Map[String, Instant] = Map.empty
    def venuePages(urls: Seq[String]): Map[String, VenueFacts] = Map.empty
    def feeds(listings: Seq[(String, String)]): Map[(String, String), ListingFeed] = Map.empty
    def films(tmdbIds: Seq[TmdbId]): Map[TmdbId, FilmCard] = Map.empty
    def filmRecords(tmdbIds: Seq[TmdbId]): Map[TmdbId, FilmCard] = Map.empty
    def filmLinks(refs: Seq[FilmRef]): Seq[Set[FilmRef]] = Nil
    def traces(listingKeys: Seq[String]): Map[String, services.identity.ListingTrace] = Map.empty
    def served(): Map[String, Option[TmdbId]] = Map.empty
  }

  /** `read` -- one of a source's blocking mirror reads -- started on a thread of its own, so the reads of a page run
   *  side by side and the request thread composes their answers rather than waiting on them. */
  def offThread[A](read: => A): scala.concurrent.Future[A] =
    scala.concurrent.Future(scala.concurrent.blocking(read))(using scala.concurrent.ExecutionContext.global)
}
