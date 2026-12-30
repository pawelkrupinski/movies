package services.tasks

import java.io.IOException
import java.time.Instant

import ch.qos.logback.classic.Level
import models.{Cinema, GermanCinema, Opening, ScrapeAttempt, SeasonWindow}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.InMemoryScrapeArchiveRepository

/** How a failed scrape or plan is worded and levelled, from what the archive knows of the venue's page. */
class GonePageScrapePolicySpec extends AnyFlatSpec with Matchers {

  private val now        = Instant.parse("2026-12-30T12:00:00Z")       // the winter: a German open-air venue is off season
  private val loggerName = classOf[GonePageScrapePolicy].getName

  private val yearRound = Cinema.all.head
  private val openAir   = new GermanCinema("Open Air Winter Test", "Open Air Winter Test", Opening.Seasonal(SeasonWindow.Germany))

  private def failedAt(archive: InMemoryScrapeArchiveRepository, cinema: Cinema, at: Instant, error: String): Unit =
    archive.record(ScrapeAttempt(cinema, None, at, listingComplete = false, films = Nil, error = Some(error)))

  private def policy(archive: InMemoryScrapeArchiveRepository) = new GonePageScrapePolicy(archive)

  private def logged(body: => Unit): Seq[(Level, String)] =
    _root_.tools.LogCapture.capture(loggerName)(body).map(event => event.getLevel -> event.getFormattedMessage)

  private val brokenForTwoDays = (archive: InMemoryScrapeArchiveRepository, cinema: Cinema) => {
    failedAt(archive, cinema, now.minusSeconds(48 * 3600), "HTTP 404 for GET https://example.org/venue")
    failedAt(archive, cinema, now.minusSeconds(3600), "HTTP 404 for GET https://example.org/venue")
  }

  "knownGone" should "hold for a venue whose page has answered gone for over a day, and for no other" in {
    val archive = new InMemoryScrapeArchiveRepository
    brokenForTwoDays(archive, yearRound)
    failedAt(archive, openAir, now.minusSeconds(3600), "HTTP 404 for GET https://example.org/new")
    val gone = policy(archive)
    gone.knownGone(yearRound, now) shouldBe true
    gone.knownGone(openAir, now) shouldBe false
    gone.knownGone(Cinema.all(1), now) shouldBe false
  }

  // Guards the ERROR alert channel: failures the code handles by policy (an off-season page, a quarantined one, a transient scrape) never raise it.
  "a failure handled by policy" should "never be logged at ERROR" in {
    val archive = new InMemoryScrapeArchiveRepository
    val offSeason = logged(policy(archive).reportPlanFailure(openAir, new RuntimeException("HTTP 404 for GET https://example.org/a"), now))
    val notYetQuarantined = logged(policy(archive).reportPlanFailure(yearRound, new RuntimeException("HTTP 404 for GET https://example.org/venue"), now))
    val transient = logged(policy(archive).reportScrapeFailure(yearRound, new IOException("timed out"), now, 1500L))
    val quarantined = new InMemoryScrapeArchiveRepository
    brokenForTwoDays(quarantined, yearRound)
    val stillGone = logged(policy(quarantined).reportPlanFailure(yearRound, new RuntimeException("HTTP 404 for GET https://example.org/venue"), now))
    val readToday = new InMemoryScrapeArchiveRepository
    readToday.record(ScrapeAttempt(yearRound, None, now.minusSeconds(3600), listingComplete = true,
      films = Seq(ChunkedFilm.of(yearRound, "Foo", 1)), error = None))
    val sameDay = logged(policy(readToday).reportScrapeFailure(yearRound, new RuntimeException("template changed"), now, 20L))
    (offSeason ++ notYetQuarantined ++ transient ++ stillGone ++ sameDay).filter(_._1 == Level.ERROR) shouldBe empty
  }

  it should "file an ERROR with its stack when a non-transient failure follows a venue never read" in {
    val failure = new RuntimeException("template changed")
    val events  = _root_.tools.LogCapture.capture(loggerName)(policy(new InMemoryScrapeArchiveRepository)
      .reportScrapeFailure(yearRound, failure, now, 20L))
    events.map(e => (e.getLevel, e.getFormattedMessage, e.getThrowableProxy.getMessage)) shouldBe
      Seq((Level.ERROR, s"Failed to refresh ${yearRound.displayName} after 20ms", "template changed"))
  }
}
