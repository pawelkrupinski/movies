package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.TmdbFilmRecordWire.{CountryReleases, DatedRelease, ReleaseDates}

/** What a film's record keeps of TMDB's `release_dates` block: the countries it dates a release in, and its cinema releases. */
class TmdbReleaseDatesSpec extends AnyFlatSpec with Matchers {
  private def dated(kind: Int, date: String, note: Option[String] = None) = DatedRelease(Some(kind), Some(date), note, None)

  private val block = ReleaseDates(Seq(
    CountryReleases(Some("GB"), Seq(dated(3, "1979-12-19"), dated(3, "2019-08-15", Some("Final Cut")), dated(4, "2001-11-01"))),
    CountryReleases(Some("DE"), Nil),
    CountryReleases(Some("XKX"), Seq(dated(3, "1980-01-01"))),
    CountryReleases(Some("AT"), Seq(DatedRelease(None, Some("1980-03-01"), None, None))),
    CountryReleases(None, Seq(dated(3, "1981-01-01")))))

  "the countries a block dates a release in" should "be those of a two-letter code with a dated release, in order" in {
    TmdbReleaseDates.releaseCountries(block) shouldBe "ATGB"
  }

  "the cinema releases a block dates" should "be its theatrical ones, an edition only where the note names one" in {
    TmdbReleaseDates.releases(block) shouldBe "GB1979-GB2019E"
  }
}
