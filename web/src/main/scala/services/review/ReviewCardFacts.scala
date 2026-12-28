package services.review

import java.time.Instant

import scala.concurrent.{ExecutionContext, Future}

import models.{ListingKey, TmdbId}

/** What the cards of the clusters on screen read from their [[ReviewSource]] — and only theirs: their members' slot
 *  rows, venue pages and feeds, and the films they weigh. */
final case class ReviewCardFacts(slots: Map[String, SlotFacts], pages: Map[String, VenueFacts],
                                 feeds: Map[(String, String), ListingFeed], films: Map[TmdbId, FilmCard]) {

  /** One member listing as its card shows it. */
  def member(k: ListingKey): MemberView = MemberView(k, slots.get(ListingKey.serialised(k)),
    k match { case ListingKey.Native(_, page, _) => pages.get(page); case _ => None }, feeds.get(k.venue -> k.rawTitle))
}

object ReviewCardFacts {

  /** The facts of `clusters`' cards, the five reads side by side: a page of cards waits on the slowest, not on their sum,
   *  and no thread waits on any of them. */
  def read(source: ReviewSource, clusters: Seq[(ReviewCluster, Option[Instant])]): Future[ReviewCardFacts] = {
    given ExecutionContext = ExecutionContext.parasitic
    val (keys, ids) = wanted(clusters)
    val slotsRead   = ReviewSource.offThread(source.slots(keys.map(ListingKey.serialised)))
    val pagesRead   = ReviewSource.offThread(source.venuePages(keys.collect { case ListingKey.Native(_, page, _) => page }))
    val feedsRead   = ReviewSource.offThread(source.feeds(keys.map(k => k.venue -> k.rawTitle)))
    val filmsRead   = ReviewSource.offThread(source.films(ids))
    val recordsRead = ReviewSource.offThread(source.filmRecords(ids))
    for
      slots   <- slotsRead
      pages   <- pagesRead
      feeds   <- feedsRead
      films   <- filmsRead
      records <- recordsRead
    yield ReviewCardFacts(slots, pages, feeds, withRecords(films, records))
  }

  /** The listings of `clusters` and the films they weigh: what their cards read. */
  private[review] def wanted(clusters: Seq[(ReviewCluster, Option[Instant])]): (Seq[ListingKey], Seq[TmdbId]) =
    (clusters.flatMap(_._1.members), clusters.flatMap { case (c, _) => c.film.toSeq ++ c.candidates.map(_.film) }.distinct)

  /** Each film as the resolver weighed it — its stored TMDB record's title, year, directors, running time and cast — with the
   *  corpus's poster (else the record's) and overview (never a live TMDB call); the corpus's facts only where no record
   *  states them. */
  def withRecords(corpus: Map[TmdbId, FilmCard], records: Map[TmdbId, FilmCard]): Map[TmdbId, FilmCard] =
    (corpus.keySet ++ records.keySet).toSeq.flatMap { tmdb =>
      ((records.get(tmdb), corpus.get(tmdb)) match {
        case (Some(r), Some(c)) => Some(FilmCard(tmdb, c.imdb.orElse(r.imdb), r.title.orElse(c.title), r.originalTitle.orElse(c.originalTitle),
          r.year.orElse(c.year), if r.directors.nonEmpty then r.directors else c.directors, r.runtime.orElse(c.runtime), c.poster.orElse(r.poster), c.overview,
          if r.cast.nonEmpty then r.cast else c.cast))
        case (r, c) => r.orElse(c)
      }).map(tmdb -> _)
    }.toMap
}
