package clients.muranow

import org.scalatest.matchers.should.Matchers
import clients.tools.{FakeHttpFetch, FixtureFile}
import org.scalatest.flatspec.AnyFlatSpec
import models.{KinoMuranow, Showtime}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.MuranowClient

import java.time.LocalDateTime

class MuranowClientSpec extends AnyFlatSpec with Matchers with _root_.clients.tools.ResultsAndDetailsByTitle[MuranowClient] {

  protected val client  = new MuranowClient(new FakeHttpFetch("kino-muranow"), today = _root_.tools.SpecClock.PinnedDay)
  protected val results = client.fetch()

  "MuranowClient.fetch" should "return 92 films from the month calendar" in {
    results.size shouldBe 92
  }

  it should "return 194 showtimes in total" in {
    results.flatMap(_.showtimes).size shouldBe 194
  }

  it should "assign Kino Muranów to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(KinoMuranow)
  }

  it should "return correct showtime counts per film" in {
    val counts = results.map(m => m.movie.title -> m.showtimes.size).toMap
    counts("Milcząca przyjaciółka") shouldBe 21
    counts("Bez wyjścia")           shouldBe 11
    counts("Tajny agent")           shouldBe 9
  }

  it should "carry the film page URL and listing poster on the bare fetch result" in {
    val m = byTitle("Milcząca przyjaciółka")
    m.filmUrl              shouldBe Some("https://kinomuranow.pl/film/milczaca-przyjaciolka")
    m.posterUrl.getOrElse("") should startWith ("https://kinomuranow.pl/sites/default/files/")
  }

  it should "enrich metadata from the /film/<slug> detail page" in {
    val d = detailFor("Milcząca przyjaciółka")
    d.runtimeMinutes shouldBe Some(147)
    d.releaseYear    shouldBe Some(2025)
    d.countries      shouldBe Seq("Niemcy", "Francja", "Węgry")
    d.genres         shouldBe Seq("Dramat")
    d.synopsis.getOrElse("").length should be > 50
  }

  it should "read a running time spelled in hours and minutes, not its hours alone" in {
    // "około 2 godzin i 50 minut, w tym jedna przerwa" (André Rieu's 2026 Christmas relay, captured 2026-11-12) was read
    // as 2 minutes, and that runtime kept the venue's billing apart from every other venue's of the concert.
    MuranowClient.parseDetail(FixtureFile.read("test/resources/fixtures/kino-muranow/kinomuranow.pl/film/andre-rieu-pada-snieg.html"))
      .runtimeMinutes shouldBe Some(170)
  }

  it should "read a bill of two films' running times as the screening's, their sum, not the first film's" in {
    // "36 min + 93 min": the short "Przechodzień" (1984) before "Jak daleko stąd, jak blisko" (1971), the page as captured by 2026-06-06
    MuranowClient.parseDetail(FixtureFile.read(
      "test/resources/fixtures/kino-muranow/kinomuranow.pl/film/100-rocznica-urodzin-tadeusza-konwickiego-przechodzien-jak-daleko-stad-jak-blisko.html"))
      .runtimeMinutes shouldBe Some(129)
  }

  it should "read cast, original title and the YouTube trailer off the detail page" in {
    val d = detailFor("Milcząca przyjaciółka")
    d.cast shouldBe Seq("Tony Leung", "Luna Wedler", "Enzo Brumm", "Sylvester Groth",
                        "Martin Wuttke", "Johannes Hegemann", "Rainer Bock", "Léa Seydoux")
    d.originalTitle shouldBe Some("Stille Freundin")
    d.trailerUrl    shouldBe Some("https://www.youtube.com/watch?v=H1jQ_5vNGYk")
  }

  it should "build /tickets/<id>/buy booking URLs" in {
    results.flatMap(_.showtimes).flatMap(_.bookingUrl).foreach { u =>
      u should startWith ("https://kinomuranow.pl/tickets/")
    }
  }

  it should "return the first Milcząca przyjaciółka showtime fully specified" in {
    byTitle("Milcząca przyjaciółka").showtimes.head shouldBe
      Showtime(LocalDateTime.of(2026, 6, 5, 15, 0), Some("https://kinomuranow.pl/tickets/26878/buy"), None, Nil)
  }

  // Regression: retrospective screenings lead the body with a credits-only line
  // ("… reż. <dir>, <country>, <year>, <NN> min"); the synopsis must be the prose
  // paragraph that follows, not the credits line.
  it should "skip a credits-only paragraph and use the prose synopsis" in {
    val synopses = results.flatMap(_.filmUrl).flatMap(client.fetchFilmDetail).flatMap(_.synopsis)
    synopses.exists(_.contains("Bohaterem \"Przechodnia\" jest")) shouldBe true
    synopses.foreach(_ should not include "reż. Andrzej Titkow, Polska, 1984, 36 min")
  }

  it should "read the detail page's age category and its language line as NAP" in {
    val guru = MuranowClient.parseDetail(FixtureFile.read("test/resources/fixtures/kino-muranow/kinomuranow.pl/film/guru.html"))
    guru.ageRating shouldBe Some("16+")
    guru.format shouldBe List("NAP")
  }
}
