package services.sharecards

import java.time.Clock

import models.{CardId, City, CityPath, CitySlug, Country, ScreeningId}
import services.readmodel.{FilmSlugs, ReadModelReader}

/**
 * A film's page in every city it screens in, on the country's public origin — the URLs a
 * re-scrape asks Facebook to fetch again ([[FacebookRescrapeDrain]]).
 */
class FilmPageUrls(reader: ReadModelReader, country: Country, clock: Clock) extends (CardId => Seq[String]) {

  /** THROWS when the read model cannot be read — an empty list is "no page to refresh". The
   *  cities come from the film's own screenings ([[ReadModelReader.findCard]], a read by `_id`
   *  range), not a scan of every screening: a burst re-scrapes hundreds of films. */
  def apply(filmId: CardId): Seq[String] = {
    val card    = reader.findCard(filmId).required
    val pagesIn = FilmPageUrls.citiesScreening(country, filmId, card.screenings.map(_._id))
    // A film screening nowhere (retired since its render) has no page: no slug read for it.
    if pagesIn.isEmpty then Seq.empty
    else FilmPageUrls.urls(pagesIn, slugFor(filmId))
  }

  // A film's slug depends on every film (collisions are settled across the corpus), so it takes a
  // read of all of `web_movies`; a burst of re-scrapes (a template change re-draws every recent
  // film) shares one read for [[FilmPageUrls.SlugsFor]]. A film the read lacks re-reads.
  private val slugsOf = FilmSlugs.forCountry(country)
  // One caller re-reads at a time, with no lock held across the read; the others are answered from the last read.
  private val slugs = new tools.concurrent.ExpiringSnapshot[(FilmSlugs, java.time.Instant)]
  private def slugFor(filmId: CardId): Option[String] = {
    val now = clock.instant()
    slugs.get(!FilmPageUrls.serves(_, filmId, now))(Some(slugsOf(reader.findAllMoviesChecked().required) -> now))
      .flatMap(_._1.slugFor(filmId))
  }
}

object FilmPageUrls {
  /** The country's cities `filmId` screens in, from the `_id`s of its screenings rows (`<filmId>|<city slug>|...`). */
  private[sharecards] def citiesScreening(country: Country, filmId: CardId, screeningIds: Seq[ScreeningId]): Seq[City] = {
    val slugs = screeningIds.map(id => CitySlug(id.value.stripPrefix(s"$filmId|").takeWhile(_ != '|'))).toSet
    country.cities.filter(c => slugs(c.slug))
  }

  /** The film's page in each of `cities`, sorted; none when it has no slug. */
  private[sharecards] def urls(cities: Seq[City], slug: Option[String]): Seq[String] =
    (for  s <- slug.toSeq; city <- cities; url <- CityPath.filmUrl(city, s)  yield url).sorted

  import scala.concurrent.duration.*
  /** How long one read of the film slugs serves re-scrapes. */
  val SlugsFor: FiniteDuration = 10.minutes

  /** Whether the slugs `held` (read at their instant) still serve `filmId` at `now`: young enough, and naming it. */
  private[sharecards] def serves(held: Option[(FilmSlugs, java.time.Instant)], filmId: CardId, now: java.time.Instant): Boolean =
    held.exists { case (read, at) => now.isBefore(at.plusMillis(SlugsFor.toMillis)) && read.slugFor(filmId).isDefined }
}
