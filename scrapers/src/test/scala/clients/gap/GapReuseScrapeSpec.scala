package clients.gap

import org.scalatest.matchers.should.Matchers
import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import models.{Cinema, CinemaMovie, HeliosOutletPark, KinoCkLublin, KinoWisla}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.{Bilety24Client, HeliosClient, HeliosVenues, NoveKinoClient}

import java.time.LocalDate
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * The three "gap" cinemas that reuse an existing, already-tested client rather
 * than a bespoke one: Kino Wisła (NoveKino chain), Helios Outlet Park (the
 * second Szczecin Helios), and Kino CK Lublin (Bilety24-hosted). Each runs the
 * real client against a recorded response (RecordGapCinemas) and must return
 * films tagged with the right Cinema, each carrying showtimes.
 */
class GapReuseScrapeSpec extends AnyFlatSpec with Matchers {

  private val captureDate = LocalDate.of(2026, 6, 7)

  private def check(label: String, cinema: Cinema)(fetch: => Seq[CinemaMovie]): Unit =
    label should "return films tagged with its cinema, each carrying showtimes" in {
      val movies = fetch
      movies should not be empty
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      movies.foreach(_.showtimes should not be empty)
    }

  check("NoveKinoClient (Kino Wisła)", KinoWisla)(
    new NoveKinoClient(new FakeHttpFetch("kino-wisla"), "wisla", KinoWisla).fetch())

  check("HeliosClient (Helios Outlet Park)", HeliosOutletPark)(
    new HeliosClient(new FakeHttpFetch("helios-outlet-park"), HeliosVenues.SzczecinOutletPark, captureDate, titles = titleNormalizer).fetch())

  check("Bilety24Client (Kino CK Lublin)", KinoCkLublin)(
    new Bilety24Client(new FakeHttpFetch("kino-ck-lublin"), "https://ck-lublin.bilety24.pl", KinoCkLublin, titles = titleNormalizer).fetch())

  // Each event page prints the venue site's default svg as its first og:image, the event's poster second.
  "Bilety24Client (Kino CK Lublin)" should "read an event's poster from the og:image after the site's default" in {
    val posters = new Bilety24Client(new FakeHttpFetch("kino-ck-lublin"), "https://ck-lublin.bilety24.pl", KinoCkLublin,
      titles = titleNormalizer).fetch().flatMap(_.posterUrl)
    posters should contain ("https://image.bilety24.pl/sf_api_thumb_400/dealer-default/1214/werdykt-plakat-data.jpg")
    all(posters) should startWith ("https://image.bilety24.pl/")
  }
}
