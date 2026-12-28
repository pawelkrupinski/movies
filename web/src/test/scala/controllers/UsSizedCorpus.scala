package controllers

import java.time.LocalDateTime

import models.{Cinema, City, Country, MovieRecord, Showtime, Source, SourceData, TmdbId, UsRoster}

/** A US read model about prod's size, built through the real projection ([[services.readmodel.TestReadModel]]):
 *  `films` films, each at `venuesPerFilm` US venues spread over the country's cities (prod, 2026-11-30: 46,863
 *  film×city schedules over 1,995 cities). Its showtimes sit on fixed local times around midnight of 2026-06-09, so a
 *  clock moved across that evening finds some just started, some just before the day turns and some the next day,
 *  on every one of the US's zones; Green River Cinema Campbellsville keeps Eastern time on a Central city's page
 *  (`UsRoster.venueZones`), so a venue off its city's clock is among them. A third of the films share one of three
 *  placeholder posters, a few have none, and two have no usable slug and one title. */
object UsSizedCorpus {
  private val offClock = UsRoster.byDisplayName("Green River Cinema Campbellsville")

  /** One venue per US city first (every city then holds films), then the rest; the venue off its city's clock first. */
  private val venues: Vector[Cinema] = {
    val us        = Country.UnitedStates.cities.toSet
    val inCountry = Cinema.all.distinct.filter(c => City.forCinema(c).exists(us)).filterNot(_ == offClock)
    val firsts    = inCountry.groupBy(c => City.forCinema(c)).values.map(_.head).toVector.sortBy(_.displayName)
    (offClock +: firsts) ++ inCountry.filterNot(firsts.contains)
  }

  private val localTimes = Seq("2026-06-09T19:00", "2026-06-09T21:40", "2026-06-09T22:31", "2026-06-09T23:29",
    "2026-06-09T23:59", "2026-06-10T00:10", "2026-06-10T13:00", "2026-06-10T23:45", "2026-06-11T18:00").map(LocalDateTime.parse)

  private def poster(film: Int): Option[String] = film % 9 match {
    case 0           => None
    case 1 | 2 | 3   => Some(s"https://static.example-placeholder${film % 3}.com/coming-soon.jpg")
    case 4 | 5       => Some(s"https://image.tmdb.org/t/p/w500/$film.jpg")
    case _           => Some(s"https://venue$film.example.com/poster.jpg")
  }

  def records(films: Int, venuesPerFilm: Int): Seq[(String, Option[Int], MovieRecord)] =
    (0 until films).map { film =>
      // Two films whose titles fold to no slug, sharing that title: the poster census keys them by title.
      val title = if film < 2 then "!!!" else s"Film $film"
      val data: Map[Source, SourceData] = (0 until venuesPerFilm).map { j =>
        val venue = venues((film * 7 + j * 131) % venues.size)
        val times = localTimes.zipWithIndex.collect { case (t, i) if (film + j + i) % 3 != 0 => Showtime(t, bookingUrl = None) }
        (venue: Source) -> SourceData(title = Some(title), releaseYear = Some(2026), showtimes = times,
          posterUrl = poster(TmdbId(film).value), filmUrl = Some(s"https://${venue.displayName.hashCode.abs}.example.com/$film"))
      }.toMap
      (title, Some(2026), MovieRecord(data = data))
    }
}
