package services.identity

import models.{CinemaMovie, KinoApollo, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

import java.time.{LocalDate, LocalDateTime}
import services.identity.measures.Listing
import tools.ThePoint.thePoint

/** The days a listing screens on, and the season a stage work billed with neither its season nor a year is broadcast in:
 *  a relay airs on its house's published dates, so the days name the production its title does not. */
class ListingScreeningsSpec extends AnyFlatSpec with Matchers {

  private def listing(title: String, at: String*): Listing =
    Listing.of(KinoApollo, CinemaMovie(Movie(title), KinoApollo, None, None, None, Nil, Nil,
      at.map(t => Showtime(LocalDateTime.parse(t), None))), SingleCountryNormalizer.titleNormalizer)

  "A listing" should "carry the days it screens on, each once" in {
    thePoint {
      listing("Samson i Dalila", "2026-12-26T18:00", "2026-12-05T18:55", "2026-12-05T21:00").screenings.days shouldBe
        Seq(LocalDate.of(2026, 12, 5), LocalDate.of(2026, 12, 26))
    }
  }

  "A stage work billed with neither its season nor a year" should "be broadcast in the season its first screening falls in" in {
    // PL Kino Amok's "Samson i Dalila" on the Met's 2026/27 broadcast date; Kino Powiśle's "OPERA-MAKBET - retransmisja"
    thePoint {
      listing("Samson i Dalila", "2026-12-05T18:55").broadcastSeason shouldBe Some(2026)
      listing("Dziewczyna z Dzikiego Zachodu", "2027-01-23T18:55").broadcastSeason shouldBe Some(2026)
      listing("OPERA-MAKBET - retransmisja", "2026-11-21T18:00").broadcastSeason shouldBe Some(2026)
      listing("Manon", "2026-07-10T18:00").broadcastSeason shouldBe Some(2026)
      // a title naming its season, or no stage work, or nothing screening, is broadcast in none
      listing("Met Opera 2026-27: Manon", "2027-04-03T18:00").broadcastSeason shouldBe None
      listing("Lalka", "2026-12-05T18:00").broadcastSeason shouldBe None
      listing("Samson i Dalila").broadcastSeason shouldBe None
      // nor one stating its running time, or crediting its director, either of which already names the staging
      Listing.of(KinoApollo, CinemaMovie(Movie("Royal Opera House: Otello", runtimeMinutes = Some(190)), KinoApollo, None, None, None, Nil, Nil,
        Seq(Showtime(LocalDateTime.parse("2027-04-24T19:00"), None))), SingleCountryNormalizer.titleNormalizer).broadcastSeason shouldBe None
      Listing.of(KinoApollo, CinemaMovie(Movie("Royal Shakespeare Company: Macbeth"), KinoApollo, None, None, None, Nil, Seq("Polly Findlay"),
        Seq(Showtime(LocalDateTime.parse("2026-10-20T19:00"), None))), SingleCountryNormalizer.titleNormalizer).broadcastSeason shouldBe None
    }
  }

  it should "be screened in that season whatever else it states, though it is searched so only stating nothing" in {
    // UK "Royal Ballet and Opera: Tosca" {Oliver Mears} [195′] on 5 May 2027: the 2026/27 season's relay
    val credited = Listing.of(KinoApollo, CinemaMovie(Movie("Royal Ballet and Opera: Tosca", runtimeMinutes = Some(195)), KinoApollo, None,
      None, None, Nil, Seq("Oliver Mears"), Seq(Showtime(LocalDateTime.parse("2027-05-05T19:00"), None))), SingleCountryNormalizer.titleNormalizer)
    thePoint {
      credited.screenedSeason shouldBe Some(2026)
      credited.broadcastSeason shouldBe None
      listing("Samson i Dalila", "2026-12-05T18:55").screenedSeason shouldBe Some(2026)
      listing("Met Opera 2026-27: Manon", "2027-04-03T18:00").screenedSeason shouldBe None
      listing("Lalka", "2026-12-05T18:00").screenedSeason shouldBe None
    }
  }

  "A listing's equality" should "hold its broadcast season, never the days it screens on" in {
    // a venue adding a showtime re-resolves nothing; a relay moving to the next season does
    thePoint {
      listing("Samson i Dalila", "2026-12-05T18:55") shouldBe listing("Samson i Dalila", "2026-12-05T18:55", "2026-12-09T18:00")
      listing("Lalka", "2026-12-05T18:00") shouldBe listing("Lalka", "2027-12-05T18:00")
      listing("Samson i Dalila", "2026-12-05T18:55") should not be listing("Samson i Dalila", "2027-12-05T18:55")
    }
  }

  it should "hold the days the model reads off a relay, its air days" in {
    // UK Flicks' "Royal Ballet & Opera 2024-25: Romeo and Juliet": its days decide whether it is the house's 2026/27 relay
    // (aired 25 May 2027) or the stale season's capture. Left out of equality, a venue adding the air day re-resolved
    // nothing, and the incremental model kept the take a whole resolve of the same listing no longer makes.
    val stale = "Royal Ballet & Opera 2024-25: Romeo and Juliet"
    listing(stale, "2027-01-10T19:00").airDays should not be empty
    listing(stale, "2027-01-10T19:00") should not be listing(stale, "2027-01-10T19:00", "2027-05-25T19:15")
    // so is a relay whose bracketed year may date its staging (Ilkley's "The Royal Ballet: The Nutcracker (2025)")
    val dated = "The Royal Ballet: The Nutcracker (2025)"
    thePoint {
      listing(dated, "2026-12-01T19:00").airDays should not be empty
      listing(dated, "2026-12-01T19:00") should not be listing(dated, "2026-12-01T19:00", "2026-12-09T19:15")
      // and a relay reading no air day keeps its equality over its days
      listing("Met Opera 2026-27: Manon", "2027-04-03T18:00") shouldBe listing("Met Opera 2026-27: Manon", "2027-04-03T18:00", "2027-04-09T18:00")
    }
  }
}
