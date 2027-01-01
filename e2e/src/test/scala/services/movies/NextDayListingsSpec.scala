package services.movies

import models.{CinemaCityChain, CinemaMovie, CinemaShowing, FilmId, KinoMuza, Movie, MovieRecord, Showtime, Source, SourceData, StoredMovieRecord, Tmdb}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, LocalDateTime}

class NextDayListingsSpec extends AnyFlatSpec with Matchers {
  private val cutoff = LocalDateTime.of(2026, 10, 21, 0, 0)
  private def listing(title: String, at: LocalDateTime*) =
    CinemaMovie(Movie(title), KinoMuza, None, None, None, Nil, Nil, at.map(Showtime(_, None)))

  "the next day's listings" should "keep a listing the venue billed with no showtimes, as the venue still bills it" in {
    // Run 528: Kino Parczew billed 'Kot prot' with no showtimes; the next day dropped it, so the film lost
    // that venue's slot although its listing had not changed.
    val billed = listing("Kot prot")
    NextDayListings.of(Map(KinoMuza -> Seq(billed)), cutoff) shouldBe Map(KinoMuza -> Seq(billed))
  }

  it should "drop the showtimes before the cutoff, and a listing that had showtimes and has none left" in {
    val ending  = listing("Lawa", cutoff.minusHours(3))
    val running = listing("Lalka", cutoff.minusHours(3), cutoff.plusHours(18))
    NextDayListings.of(Map(KinoMuza -> Seq(ending, running)), cutoff) shouldBe
      Map(KinoMuza -> Seq(running.copy(showtimes = Seq(Showtime(cutoff.plusHours(18), None)))))
  }

  "a chain's network detail slot" should "be told apart from a venue's and an enrichment source's slot, however it is keyed" in {
    // Run 528 after 0f9282da4: the Cinema City detail slot is keyed by the bare network cinema, which a
    // CinemaShowing-only match missed, so its day-two arrival still read as churn.
    NextDayListings.isNetworkSlot(CinemaCityChain) shouldBe true
    NextDayListings.isNetworkSlot(CinemaShowing(CinemaCityChain, "straykids")) shouldBe true
    NextDayListings.isNetworkSlot(KinoMuza) shouldBe false
    NextDayListings.isNetworkSlot(CinemaShowing(KinoMuza, "kotprot")) shouldBe false
    NextDayListings.isNetworkSlot(Tmdb) shouldBe false
  }

  "the year's turn" should "come before a next day in another UTC year, where the corpus settles first" in {
    // Verify scrape recording #139: the harness clock starts in June 2026, the recording's next day was 2027-01-01, and
    // the agreement's re-decisions for the new year read as listings rewritten without a change.
    val boot = Instant.parse("2026-06-08T12:00:00Z")
    NextDayListings.yearTurn(boot, Instant.parse("2027-01-01T00:00:00Z")) shouldBe Some(Instant.parse("2027-01-01T00:00:00Z"))
    NextDayListings.yearTurn(boot, Instant.parse("2027-02-10T05:00:00Z")) shouldBe Some(Instant.parse("2027-01-01T00:00:00Z"))
  }

  it should "be none within a year, as UTC reads it: Warsaw's midnight of 1 January is still the old one" in {
    val boot = Instant.parse("2026-06-08T12:00:00Z")
    NextDayListings.yearTurn(boot, Instant.parse("2026-12-31T00:00:00Z")) shouldBe None
    NextDayListings.yearTurn(boot, Instant.parse("2026-12-31T23:00:00Z")) shouldBe None
    NextDayListings.yearTurn(Instant.parse("2027-01-01T00:00:00Z"), Instant.parse("2027-01-02T00:00:00Z")) shouldBe None
  }

  "a record the next day leaves alone" should "be one that differs only in when its no-match was dated and in a chain's arrived detail" in {
    val first = StoredMovieRecord("Lalka", Some(2026), MovieRecord(data = Map[Source, SourceData](
      CinemaShowing(KinoMuza, "lalka") -> SourceData(title = Some("Lalka")))), FilmId("lalka"))
    val arrived = first.copy(record = first.record.copy(data = first.record.data + (CinemaCityChain -> SourceData(title = Some("Lalka")))))
    NextDayListings.sameButForTheDay(first, arrived) shouldBe true
    NextDayListings.sameButForTheDay(arrived, first) shouldBe false // lost, not arrived
    val rated = first.copy(record = first.record.copy(imdbRating = Some(6.4)))
    NextDayListings.sameButForTheDay(first, rated) shouldBe false
  }
}
