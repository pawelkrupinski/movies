package services.identity.measures

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, Hit}

/** What TMDB's release dates say of a film in a country, and a hit's restating of the record it was read off. */
class FilmReleaseDatingSpec extends AnyFlatSpec with Matchers {
  private def film(releaseCountries: Option[String]) = Film("Lalka", releaseCountries = releaseCountries)

  "a film's release dating in a country" should "be unknown while its release dates were not fetched" in {
    film(None).releasedIn("PL") shouldBe ReleaseDating.Unknown
  }

  it should "be dated where TMDB dates a release there, whichever place it holds among the countries" in {
    (film(Some("PL")).releasedIn("PL"), film(Some("DEPLUS")).releasedIn("PL"), film(Some("DEPLUS")).releasedIn("US")) shouldBe
      (ReleaseDating.Dated, ReleaseDating.Dated, ReleaseDating.Dated)
  }

  it should "be undated where TMDB dates releases elsewhere only" in {
    (film(Some("DEUS")).releasedIn("PL"), film(Some("PLDE")).releasedIn("US")) shouldBe (ReleaseDating.Undated, ReleaseDating.Undated)
  }

  "a hit read beside its record" should "share the record's own texts and year where they equal the hit's, and keep its own where they differ" in {
    val record = Film("Lalka", Some("The Doll"), year = Some(1968))
    val same   = Hit(TmdbId(1), new String("Lalka"), Some(new String("The Doll")), Some(1968), 2.0)
    val other  = Hit(TmdbId(2), "Lalka (1977)", Some("Doll"), Some(1977), 1.0)
    val shared = Film.sharingRecord(Map(1 -> same, 2 -> other), Answer.Known(Some(record)))
    (shared(1).title eq record.title, shared(1).originalTitle eq record.originalTitle, shared(1).year eq record.year) shouldBe (true, true, true)
    (shared(1), shared(2) eq other) shouldBe (same, true)
  }

  it should "leave the hits as they are when the record is not known" in {
    val hits = Map(1 -> Hit(TmdbId(1), "Lalka", None, None, 1.0))
    Film.sharingRecord(hits, Answer.Known(None)) should be theSameInstanceAs hits
  }
}
