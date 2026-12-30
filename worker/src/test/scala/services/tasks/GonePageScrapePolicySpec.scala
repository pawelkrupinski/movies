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

  "reportPlanFailure" should "say INFO that a gone page of an off-season venue is the season" in {
    val archive = new InMemoryScrapeArchiveRepository
    val events  = logged(policy(archive).reportPlanFailure(openAir, new RuntimeException("HTTP 404 for GET https://example.org/a"), now))
    events shouldBe Seq(Level.INFO -> "chunked plan for Open Air Winter Test found its page gone off-season: HTTP 404 for GET https://example.org/a")
  }

  it should "say INFO that a quarantined page still gone is its daily re-probe answering" in {
    val archive = new InMemoryScrapeArchiveRepository
    brokenForTwoDays(archive, yearRound)
    val events = logged(policy(archive).reportPlanFailure(yearRound, new RuntimeException("HTTP 404 for GET https://example.org/venue"), now))
    events.map(_._1) shouldBe Seq(Level.INFO)
    events.map(_._2).head should startWith (s"chunked plan for ${yearRound.displayName} found its quarantined page still gone")
  }

  it should "warn about a gone page that is not yet quarantined, and about any other failure" in {
    val archive = new InMemoryScrapeArchiveRepository
    val gone    = logged(policy(archive).reportPlanFailure(yearRound, new RuntimeException("HTTP 404 for GET https://example.org/venue"), now))
    val broken  = logged(policy(archive).reportPlanFailure(openAir, new RuntimeException("HTTP 500 for GET https://example.org/venue"), now))
    (gone.map(_._1), broken.map(_._1)) shouldBe (Seq(Level.WARN), Seq(Level.WARN))
  }

  "reportScrapeFailure" should "warn about a transient failure" in {
    val events = logged(policy(new InMemoryScrapeArchiveRepository)
      .reportScrapeFailure(yearRound, new IOException("timed out"), now, 1500L))
    events shouldBe Seq(Level.WARN -> s"Failed to refresh ${yearRound.displayName} after 1500ms: timed out")
  }

  it should "warn when the venue was read within the day before the scrape started" in {
    val archive = new InMemoryScrapeArchiveRepository
    archive.record(ScrapeAttempt(yearRound, None, now.minusSeconds(3600), listingComplete = true,
      films = Seq(ChunkedFilm.of(yearRound, "Foo", 1)), error = None))
    val events = logged(policy(archive).reportScrapeFailure(yearRound, new RuntimeException("template changed"), now, 20L))
    events.map(_._1) shouldBe Seq(Level.WARN)
  }

  it should "file an ERROR with its stack when a non-transient failure follows a venue never read" in {
    val failure = new RuntimeException("template changed")
    val events  = _root_.tools.LogCapture.capture(loggerName)(policy(new InMemoryScrapeArchiveRepository)
      .reportScrapeFailure(yearRound, failure, now, 20L))
    events.map(e => (e.getLevel, e.getFormattedMessage, e.getThrowableProxy.getMessage)) shouldBe
      Seq((Level.ERROR, s"Failed to refresh ${yearRound.displayName} after 20ms", "template changed"))
  }
}
