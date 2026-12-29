package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.measures.{Candidate, Film, MeasuredListing, Scored}

/** The CURRENT-RELEASE veto ([[ReleaseVeto.ofCurrent]]): DE City-Kinos' and KommKino's "The Killer", Filmstarts and kinoheld
 *  copying the 2024 Peacock remake's year, while TMDB dates Woo's 1989 film's German re-release in the week they screen it. */
class ReleaseVetoSpec extends AnyFlatSpec with Matchers {
  private val listing = MeasuredListing("The Killer")
  private def scored(id: Int, film: Film): Scored =
    PlainScored(Candidate(TmdbId(id), film), 0.5, Map.empty, denial = None, listing, Some(1))
  /** A film TMDB dates releases of in Germany: `releases` its cinema ones run together, `None` when not fetched. */
  private def film(year: Int, releases: Option[String], countries: Option[String] = Some("DE")) =
    Film("The Killer", year = Some(year), releaseCountries = countries, releases = releases)

  private val (original, remake) = (scored(1, film(1989, Some("DE2026S"))), scored(2, film(2024, Some(""))))
  private def vetoed(scoredFilms: Scored*)(season: Option[Int] = Some(2026), ownBacked: Scored => Boolean = _ => false) =
    ReleaseVeto.ofCurrent("DE", season, scoredFilms, _ => true, ownBacked).keySet.map(_.value)

  "A namesake streamed only in the venue's country" should "be vetoed beside the namesake the cinemas there show in the listing's season" in {
    ReleaseVeto.ofCurrent("DE", Some(2026), Seq(original, remake), _ => true, _ => false) shouldBe Map(TmdbId(2) -> ReleaseVeto.why("DE", TmdbId(1)))
  }

  it should "stay unvetoed when the listing names no season, or the venue's own facts back it" in {
    vetoed(original, remake)(season = None) shouldBe empty
    vetoed(original, remake)(ownBacked = _ == remake) shouldBe empty
    vetoed(original, remake)() shouldBe Set(2)
  }

  it should "be vetoed by a release in the season or the year after, not by an older or a later one" in {
    def beside(releases: String) = vetoed(scored(1, film(1989, Some(releases))), remake)()
    beside("DE2026S") shouldBe Set(2)
    beside("DE2027S") shouldBe Set(2)
    beside("DE2025S") shouldBe empty
    beside("DE2028S") shouldBe empty
    beside("AT2026S") shouldBe empty                    // another country's release
    thePoint { beside("DE2026E") shouldBe Set(2) }      // an edition's release counts as a cinema one
  }

  it should "be streamed only when TMDB dates its releases there, none of them a cinema one, and it is recent but not current" in {
    def remakeOf(year: Int, releases: Option[String], countries: Option[String] = Some("DE")) = vetoed(original, scored(2, film(year, releases, countries)))()
    remakeOf(2024, Some("")) shouldBe Set(2)
    remakeOf(2024, None) shouldBe empty                 // releases not fetched
    remakeOf(2024, Some("DE2024S")) shouldBe empty      // it had a cinema release there
    remakeOf(2024, Some(""), Some("AT")) shouldBe empty // TMDB dates no release there at all
    remakeOf(2025, Some("")) shouldBe empty             // last year's film is current
    remakeOf(2021, Some("")) shouldBe Set(2)            // ReleaseVeto.StreamingEraYears back
    remakeOf(2020, Some("")) shouldBe empty             // an older film's releases are recorded sparsely
  }
}
