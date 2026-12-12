package clients.own_sites_de

import clients.tools.{FakeHttpFetch, WebediaVenues}
import models.{Cinema, GermanRoster, TimeZones, WebediaTheaterId}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{WixEventsClient, WixFilmLine}

import java.time.{LocalDate, LocalDateTime}

/** Replays Steinhaus Bautzen's Wix events page (https://www.steinhaus-bautzen.de/kino,
 *  2026-10-12, cut to its `wix-warmup-data` block): its film Wednesdays, beside the
 *  Bischofswerda club's "Herbstkino" evenings the same list holds. */
class WixEventsClientSpec extends AnyFlatSpec with Matchers with OptionValues {
  private val Page      = "https://www.steinhaus-bautzen.de/kino"
  private val steinhaus: Cinema = WebediaVenues.at(GermanRoster.theaterIdByCinema, WebediaTheaterId("A2231"))

  private def fetch(today: LocalDate) =
    new WixEventsClient(new FakeHttpFetch("steinhaus-bautzen", strict = true), Page, "02625", TimeZones.Germany, steinhaus, today).fetch()

  private val movies = fetch(LocalDate.of(2026, 10, 12))

  "WixEventsClient" should "read the venue's own evenings, in its time zone, without their label" in {
    movies.map(m => m.movie.title -> m.showtimes.map(_.dateTime)).toMap shouldBe Map(
      "Nur ein kleines bisschen Glück" -> Seq(LocalDateTime.of(2026, 10, 21, 20, 0)),
      // 17:30 UTC after the clocks go back on the 25th: 18:30 in Bautzen.
      "Vier Minus Drei"                -> Seq(LocalDateTime.of(2026, 10, 27, 18, 30)),
      "A Sad And A Beautiful World"    -> Seq(LocalDateTime.of(2026, 10, 28, 20, 0)),
      "Spaziergang nach Syrakus"       -> Seq(LocalDateTime.of(2026, 11, 4, 20, 0)),
      "Vaterland"                      -> Seq(LocalDateTime.of(2026, 11, 11, 20, 0)),
      "Der Heimatlose"                 -> Seq(LocalDateTime.of(2026, 11, 25, 20, 0)),
    )
    movies.map(_.cinema).toSet shouldBe Set(steinhaus)
  }

  it should "read genre, countries, year, runtime and director off the description's credit line" in {
    val byTitle = movies.map(m => m.movie.title -> m).toMap
    val kleines = byTitle("Nur ein kleines bisschen Glück")
    (kleines.movie.genres, kleines.movie.countries, kleines.movie.releaseYear, kleines.movie.runtimeMinutes, kleines.director) shouldBe
      ((Seq("Tragikomödie"), Seq("Frankreich"), Some(2025), Some(104), Seq("Pascal Elbé")))
    // no production year on the line, and a credit without its "R.:" label
    val vaterland = byTitle("Vaterland").movie
    (vaterland.countries, vaterland.releaseYear, vaterland.runtimeMinutes) shouldBe ((Seq("Polen", "Deutschland", "Frankreich"), None, Some(82)))
    byTitle("Spaziergang nach Syrakus").director shouldBe Seq("Lars Jessen")
    byTitle("A Sad And A Beautiful World").movie.countries shouldBe Seq("Libanon", "Deutschland")
  }

  it should "carry the event's image as the poster and nothing invented for a talk evening without a credit line" in {
    val byTitle = movies.map(m => m.movie.title -> m).toMap
    byTitle("Vaterland").posterUrl.value should startWith("https://static.wixstatic.com/media/")
    val talk = byTitle("Vier Minus Drei")
    (talk.movie.runtimeMinutes, talk.movie.genres, talk.director) shouldBe ((None, Nil, Nil))
  }

  it should "read three-letter country codes as countries" in {
    WixFilmLine.parse("Familiendrama / DE, NOR, DK, SWE / 2025 / 132 Min. / R.: Joachim Trier").value.countries shouldBe
      Seq("Deutschland", "Norwegen", "Dänemark", "Schweden")
  }

  it should "leave out a partner's evenings on the same list" in {
    // "HERBSTKINO IM B28: Hamnet" is at Belmsdorfer Str. 28, 01877 Bischofswerda.
    movies.map(_.movie.title).filter(_.toLowerCase(java.util.Locale.ROOT).contains("hamnet")) shouldBe empty
  }

  it should "drop the evenings already past" in {
    fetch(LocalDate.of(2026, 11, 5)).map(_.movie.title).toSet shouldBe Set("Vaterland", "Der Heimatlose")
  }

  it should "strip only a 'Kino' label off a title" in {
    WixEventsClient.filmTitle("KINO-Extra: Vier Minus Drei") shouldBe "Vier Minus Drei"
    WixEventsClient.filmTitle("Kino: Vaterland") shouldBe "Vaterland"
    WixEventsClient.filmTitle("Mission: Impossible") shouldBe "Mission: Impossible"
  }

  it should "fail on a page with no events data rather than report an empty programme" in {
    an[IllegalStateException] should be thrownBy WixEventsClient.parse("<html></html>", "02625", TimeZones.Germany, steinhaus)
  }
}
