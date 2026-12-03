package services.venuepages

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{DetailFetchOutcome, FilmDetail}

/** What a page read tells the uptime recorder, and what a detail landing reads off its task. */
class RecordedPageReaderFailureSpec extends AnyFlatSpec with Matchers {

  "RecordedPageReader.failureOf" should "report a fetched page as no failure" in {
    RecordedPageReader.failureOf(DetailFetchOutcome.Fetched(FilmDetail()), "p") shouldBe None
  }

  it should "word a failed fetch and a gone page" in {
    RecordedPageReader.failureOf(DetailFetchOutcome.Failed, "p") shouldBe Some("detail fetch returned nothing for p")
    RecordedPageReader.failureOf(DetailFetchOutcome.Gone(404), "p") shouldBe Some("detail page gone (HTTP 404) for p")
  }

  "DetailRowLanding.AskedRow" should "read the title, a numeric year and the stored key off the payload" in {
    val payload = Map(EnrichDetailsTasks.TitleKey -> "Film", EnrichDetailsTasks.YearKey -> "2024", EnrichDetailsTasks.RowKey -> "k")
    DetailRowLanding.AskedRow.of(payload) shouldBe DetailRowLanding.AskedRow("Film", Some(2024), Some("k"))
  }

  it should "fall back for a payload queued before the key rode along: empty title, no year, no key" in {
    DetailRowLanding.AskedRow.of(Map(EnrichDetailsTasks.YearKey -> "")) shouldBe DetailRowLanding.AskedRow("", None, None)
    DetailRowLanding.AskedRow.of(Map(EnrichDetailsTasks.YearKey -> "x")).year shouldBe None
  }
}
