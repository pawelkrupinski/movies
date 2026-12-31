package controllers

import java.time.{Clock, LocalDate, LocalDateTime, ZoneOffset}

import models.{City, Country, ResolvedMovie}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.{TestReadModel, WebReadModel}
import ratchets.testsupport.Equivalence

/**
 * What one minute's sample of the served-film gauges costs, and that it counts what the pages list.
 *
 * The sampler used to build every city's schedules ([[MovieControllerService.toSchedules]]) to count them: in the US,
 * 46,863 film×city schedules over 1,995 cities every minute, through a schedule cache of 10,000 — so it rebuilt most
 * of them each time (7 MB/s of allocation, ~0.07 of a core, on a pod serving 0.3 requests a second) and evicted what
 * the pages had cached. It now counts from the rows ([[MovieControllerService.servedFilms]]). The frozen copy of the
 * schedule-built reading below holds it to the same exposition, byte for byte.
 */
class WebMovieMetricsSamplingSpec extends AnyFlatSpec with Matchers {

  private lazy val usReadModel = TestReadModel.fromRecords(UsSizedCorpus.records(films = 400, venuesPerFilm = 8))

  /** A clock at `utc`: across the evening of 2026-06-09 in every US zone, the corpus's showtimes lapse one by one. */
  private def clockAt(utc: String): Clock = Clock.fixed(LocalDateTime.parse(utc).atZone(ZoneOffset.UTC).toInstant, ZoneOffset.UTC)

  /** Each instant the US corpus is read at: before the evening's shows, as each one starts (30 minutes' grace either
   *  side) in each zone, around midnight, and the next day. */
  private val usInstants = Seq("2026-06-09T12:00", "2026-06-09T23:00", "2026-06-10T01:40", "2026-06-10T02:10",
    "2026-06-10T03:00", "2026-06-10T03:59", "2026-06-10T04:01", "2026-06-10T04:29", "2026-06-10T04:31",
    "2026-06-10T05:00", "2026-06-10T06:05", "2026-06-10T07:00", "2026-06-10T07:40", "2026-06-10T09:30", "2026-06-11T06:00")

  "the sampled gauges" should "be the ones the schedules read, at every instant across the US's evening" in {
    val verdict = Equivalence.assertEquivalent[String](usInstants,
      frozen  = utc => WebMovieMetricsSamplingSpec.scheduleBuiltReading(new MovieControllerService(usReadModel, clockAt(utc)), Country.UnitedStates, 2),
      current = utc => WebMovieMetricsSamplingSpec.sampledReading(new MovieControllerService(usReadModel, clockAt(utc)), Country.UnitedStates, 2),
      minimum = usInstants.size)
    info(s"${verdict.compared} instants, ${verdict.distinct} distinct expositions")
  }

  /** A [[MovieControllerService]] counting the schedules it builds. */
  private final class CountingService(readModel: WebReadModel, clock: Clock) extends MovieControllerService(readModel, clock) {
    var built = 0
    override private[controllers] def filmSchedule(resolved: ResolvedMovie, cinemaFilmUrls: Seq[(models.Cinema, String)],
                                                   showings: Seq[(LocalDate, Seq[CinemaShowtimes])], city: City, asOf: LocalDate): FilmSchedule = {
      built += 1
      super.filmSchedule(resolved, cinemaFilmUrls, showings, city, asOf)
    }
  }

  "a sample" should "build no schedule, so it neither pays for one nor evicts what the pages cached (3,198 built here before)" in {
    val service = new CountingService(usReadModel, clockAt("2026-06-10T03:00"))
    val metrics = new WebMovieMetrics(service, Country.UnitedStates, threadPools = tools.ThreadPools.Unmanaged)
    metrics.sample()
    metrics.render() should include regex "scope=\"all\"} [1-9]"
    service.built shouldBe 0
  }
}

/** The two readings of the gauges compared here and over the fixture corpus (`WebMovieMetricsFixtureSpec`). */
object WebMovieMetricsSamplingSpec {
  /** The gauges as the sampler read them from built schedules, frozen: every city's schedules, its count, those
   *  showing tomorrow, and the poster census over every schedule of the country, last one per film key winning. */
  def scheduleBuiltReading(service: MovieControllerService, country: Country, floor: Int): Seq[String] = {
    val perCity = country.cities.map(c => c -> service.toSchedules(c, service.nowIn(c)))
    val counts  = perCity.map { case (c, schedules) =>
      val tomorrow = service.nowIn(c).toLocalDate.plusDays(1)
      WebMovieMetrics.CityCounts(c.slug, all = schedules.size, tomorrow = schedules.count(_.showsOn(tomorrow)))
    }
    val posters = perCity.flatMap(_._2).map(s => s.slug.getOrElse(s.movie.title) ->
      PosterCensus.CardPosters(s.posterHref.map(_.url), s.fallbackPosterHrefs.map(_.url)))
    (WebMovieMetrics.render(counts, country.code) + PosterCensus.of(posters, floor).render(country.code)).linesIterator.toSeq
  }

  def sampledReading(service: MovieControllerService, country: Country, floor: Int): Seq[String] = {
    val metrics = new WebMovieMetrics(service, country, posterHostFloor = floor, threadPools = tools.ThreadPools.Unmanaged)
    metrics.sample()
    metrics.render().linesIterator.toSeq
  }
}
