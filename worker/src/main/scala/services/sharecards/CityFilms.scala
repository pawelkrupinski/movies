package services.sharecards

import models.{CardId, CitySlug, HomeCard}

import java.time.Instant

import scala.concurrent.duration.*

import play.api.Logging
import services.readmodel.{ReadModelReader, ScreeningRef}

/** Each of `cities`' (slugs') films, the most widely shown first, for its city card ([[CityCardWriter]]).
 *
 *  And the whole country's, under [[HomeCard.Slug]], for its home card: the films with the most screenings'
 *  venues over all those cities.
 *
 *  From one read of the screenings' ids, kept for an hour: a render needs a city's films, and one `_id` scan an hour
 *  (the janitor's daily prune reads the same) is cheaper than a query per city on a collection with no city index.
 *  Held: each place's first [[CityFilms.Candidates]] film ids -- strings the ids already are -- so at most
 *  (cities + 1) × 24 references. */
final class CityFilms(reader: ReadModelReader, cities: Set[CitySlug]) extends Logging {
  import CityFilms.{Candidates, FilmsMaxAge}

  private final case class Films(byCity: Map[CitySlug, Vector[CardId]], readAt: Instant)
  // The last read: one render re-reads it once it is an hour old, the others drawing from it meanwhile.
  private val films = new tools.concurrent.ExpiringSnapshot[Films]

  /** The city's films, the most widely shown first, the read judged old by `now`. Throws when no read has ever succeeded. */
  def of(citySlug: CitySlug, now: Instant): Vector[CardId] = {
    val snapshot = films.get(!_.exists(_.readAt.isAfter(now.minusMillis(FilmsMaxAge.toMillis)))) {
      val read = reader.findAllScreeningRefsChecked().answered.map(refs => Films(rank(refs), now))
      if read.isEmpty then logger.warn("city cards: web_screenings read failed — drawing from the last read, if any.")
      read
    }.getOrElse(throw new IllegalStateException("no read of web_screenings has succeeded yet"))
    snapshot.byCity.getOrElse(citySlug, Vector.empty)
  }

  private def rank(refs: Seq[ScreeningRef]): Map[CitySlug, Vector[CardId]] = {
    val venues = scala.collection.mutable.HashMap.empty[CitySlug, scala.collection.mutable.HashMap[CardId, Int]]
    for
      ref   <- refs
      city  <- ref.citySlug if cities(city)
      place <- Seq(city, HomeCard.Slug)
    do {
      val counts = venues.getOrElseUpdate(place, scala.collection.mutable.HashMap.empty)
      counts.update(ref.filmId, counts.getOrElse(ref.filmId, 0) + 1)
    }
    venues.iterator.map { case (slug, counts) =>
      slug -> counts.toVector.sortBy { case (film, n) => (-n, film) }.iterator.take(Candidates).map(_._1).toVector
    }.toMap
  }
}

object CityFilms {
  /** The films' ranking is re-read at most this often. */
  val FilmsMaxAge: FiniteDuration = 1.hour

  /** How many of a city's films are kept as poster candidates: twice the posters a card draws, as
   *  some have no poster cached. */
  val Candidates: Int = tools.CityCardRenderer.PosterCount * 2
}
