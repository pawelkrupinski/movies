package clients.tools

import models.UsRoster
import services.cinemas.common.{BoxOfficeTheaterId, GatsbyBoxOfficeClient, ListingLedger, ListingReads}
import services.cinemas.us.{AlamoDrafthouseClient, AlamoVenueSlug}
import tools.RealHttpFetch

import java.time.{LocalDate, ZoneId}

/**
 * Record the live US chain responses as fixtures for `AlamoDrafthouseClientSpec`,
 * `ShowcaseUsClientSpec` and `LandmarkClientSpec` to replay.
 *
 * Run with `sbt "scrapers/Test/runMain clients.tools.RecordUsChains"`. Pass a date
 * as the single argument to pin `today` (the Webedia schedule URL carries
 * `from`/`to`, so its fixture filename is date-dependent and the spec pins the
 * same day); with no argument it records for today and the specs must be updated
 * to match.
 *
 * Paced by `RealHttpFetch`'s own per-host rows — `drafthouse.com`,
 * `showcasecinemas.com` and `landmarktheatres.com` each earn one, so this
 * recorder cannot out-run the origins even though it is a burst of one-off calls.
 */
object RecordUsChains {

  val commandLine: _root_.tools.CommandLine = _root_.tools.CommandLine("RecordUsChains", "Records the live US chain responses as fixtures.")
    .withPositionals(_root_.tools.CommandLine.Positional("today", "the day recorded for, yyyy-mm-dd (default: today in Chicago)"))

  /** The day named — one that is no date stops the tool. */
  def dayOf(arguments: _root_.tools.CommandLine.Arguments): Option[LocalDate] = arguments.positional("today").map(day =>
    scala.util.Try(LocalDate.parse(day)).getOrElse(arguments.fail(s"<today> wants a yyyy-mm-dd date, got $day")))

  def main(args: Array[String]): Unit = {
    val today = dayOf(commandLine.parseOrExit(args)).getOrElse(models.VenueClock.system.today(ZoneId.of("America/Chicago")))
    println(s"recording for today=$today")

    def cinema(name: String) =
      UsRoster.byDisplayName.getOrElse(name, sys.error(s"no US roster venue named '$name'"))

    // Alamo — Lakeline (Austin, 300 sessions over 44 days when captured).
    // Every show's detail beside it, plus Last Shot (the 2026 film a same-titled 2020
    // one shadows), which the venue did not list when captured.
    val alamoFetch = new RecordingHttpFetch("alamo-drafthouse", new RealHttpFetch())
    val alamo = new AlamoDrafthouseClient(alamoFetch, alamoFetch,
      AlamoVenueSlug("lakeline"), cinema("Alamo Drafthouse Lakeline"), today = today)
    val alamoFilms = report("Alamo Lakeline", alamo.fetch())
    (alamoFilms.flatMap(_.filmUrl) :+ s"${AlamoDrafthouseClient.BaseUrl}/show/last-shot").foreach(alamo.fetchFilmDetail)

    // Showcase US — Legacy Place (Dedham MA), the deepest-horizon venue of the 13.
    val showcase = new GatsbyBoxOfficeClient(
      new RecordingHttpFetch("showcase-us", new RealHttpFetch()),
      GatsbyBoxOfficeClient.ShowcaseUsBaseUrl, BoxOfficeTheaterId("X0C11"), cinema("Showcase Legacy Place Dedham"),
      timeZone = java.time.ZoneId.of("America/New_York"),
      venuePath = Some("/theaters/x0c11-showcase-cinema-de-lux-legacy-place"),
      today = today)
    report("Showcase Legacy Place", showcase.fetch())

    // Landmark — Nuart (West LA), a single-screen repertory house: the shape most
    // exposed to a short horizon, and the one whose own feed beat flicks.us by the
    // widest margin (32 advertised days against 27).
    val landmark = new GatsbyBoxOfficeClient(
      new RecordingHttpFetch("landmark", new RealHttpFetch()),
      GatsbyBoxOfficeClient.LandmarkBaseUrl, BoxOfficeTheaterId("X00CW"), cinema("Landmark Nuart Theatre"),
      timeZone = java.time.ZoneId.of("America/Los_Angeles"),
      venuePath = Some("/theaters/x00cw-landmark-nuart-theatre-west-los-angeles"),
      today = today)
    report("Landmark Nuart", landmark.fetch())

    // An IDLE venue, captured for real rather than hand-emptied: ask the same
    // endpoint for a window years past anything on sale and the platform answers
    // with its genuine "nothing scheduled" body. That is a real recorded response
    // to a real request, which a payload we edited ourselves would not be.
    //
    // Recorded into the SAME fixture directory as the populated window: the
    // schedule URL carries `from`/`to`, so the two windows are distinct fixture
    // keys, and the chain catalogue (340KB / 700KB) is then shared rather than
    // checked in twice.
    val idleDay = LocalDate.of(2029, 1, 1)
    val showcaseIdle = new GatsbyBoxOfficeClient(
      new RecordingHttpFetch("showcase-us", new RealHttpFetch()),
      GatsbyBoxOfficeClient.ShowcaseUsBaseUrl, BoxOfficeTheaterId("X0C11"), cinema("Showcase Legacy Place Dedham"),
      timeZone = java.time.ZoneId.of("America/New_York"), today = idleDay)
    report("Showcase (idle window)", showcaseIdle.fetch())

    val landmarkIdle = new GatsbyBoxOfficeClient(
      new RecordingHttpFetch("landmark", new RealHttpFetch()),
      GatsbyBoxOfficeClient.LandmarkBaseUrl, BoxOfficeTheaterId("X00CW"), cinema("Landmark Nuart Theatre"),
      timeZone = java.time.ZoneId.of("America/Los_Angeles"), today = idleDay)
    report("Landmark (idle window)", landmarkIdle.fetch())
  }

  /** The scrape's films, counted, and how many of its pages failed: a recording with a page missing is no recording. */
  private def report(label: String, scrape: ListingLedger ?=> Seq[models.CinemaMovie]): Seq[models.CinemaMovie] = {
    val (films, reads) = ListingReads.during(scrape)
    val showtimes = films.flatMap(_.showtimes)
    val days      = showtimes.map(_.dateTime.toLocalDate).distinct.sorted
    val pages     = if reads.complete then "" else s", ${reads.failed.size} PAGE(S) FAILED -- do not keep this recording"
    println(f"$label%-24s ${films.size}%3d films, ${showtimes.size}%5d showtimes, " +
      f"${days.size}%3d days ${days.headOption.fold("-")(_.toString)} .. ${days.lastOption.fold("-")(_.toString)}$pages")
    films
  }
}
