package services.sharecards

import models.CardId

import java.time.Instant

import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What expanding one claimed film writes, decided over its pages' read alone. */
class RescrapeFilmExpansionSpec extends AnyFlatSpec with Matchers {

  private val now  = Instant.parse("2026-11-30T12:00:00Z")
  private def film(attempts: Int) = RescrapeEntry("pl", RescrapeTarget.FilmPages("pl", CardId("film-1")), now, attempts)

  "A film whose pages were read" should "queue each page, marked with its preview, and complete" in {
    val expansion = RescrapeFilmExpansion.expansion(film(1), CardId("film-1"), Success(Seq("https://a" -> true, "https://b" -> false)), "pl", now)
    expansion shouldBe RescrapeFilmExpansion.Expansion(
      Seq(RescrapeEntry("pl", RescrapeTarget.Page("https://a", true), now), RescrapeEntry("pl", RescrapeTarget.Page("https://b", false), now)),
      retryAt = None, tools.TickRun.Completed)
  }

  "A film whose pages could not be read" should "be put back on its backoff, and dropped past its attempts" in {
    val deferred = RescrapeFilmExpansion.expansion(film(2), CardId("film-1"), Failure(new RuntimeException("503")), "pl", now)
    deferred.pages shouldBe Nil
    deferred.retryAt shouldBe Some(now.plusMillis(RescrapePacing.backoff(2).toMillis))
    deferred.run shouldBe tools.TickRun.Incomplete
    deferred.deferral shouldBe Some("share card: re-scrape of film-1 deferred, its pages could not be read: 503")

    val dropped = RescrapeFilmExpansion.expansion(film(RescrapePacing.MaxAttempts), CardId("film-1"), Failure(new RuntimeException("503")), "pl", now)
    dropped.retryAt shouldBe None
    dropped.run shouldBe tools.TickRun.Incomplete
    dropped.warning.exists(_.contains("dropped")) shouldBe true
  }

  "A film entry" should "name its film" in {
    RescrapeFilmExpansion.filmIdOf(film(0)) shouldBe CardId("film-1")
  }
}
