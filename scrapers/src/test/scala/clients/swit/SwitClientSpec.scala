package clients.swit

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import clients.tools.FakeHttpFetch
import models.{KinoSwit, Showtime}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.SwitClient

import java.time.LocalDateTime

class SwitClientSpec extends AnyFlatSpec with Matchers {

  private val client  = new SwitClient(new FakeHttpFetch("kino-swit"))
  private val results = client.fetch()
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  "SwitClient.fetch" should "return 2 films and 10 showtimes from the single listing page" in {
    results.size shouldBe 2
    results.flatMap(_.showtimes).size shouldBe 10
  }

  it should "assign Kino Świt to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(KinoSwit)
  }

  it should "read runtime/year off the listing and absolute showtime dates" in {
    val m = byTitle("Diabeł ubiera się u Prady 2")
    m.movie.runtimeMinutes shouldBe Some(119)
    m.movie.releaseYear    shouldBe Some(2026)
    m.showtimes.size       shouldBe 4
    byTitle("Zawodowcy").showtimes.size shouldBe 6
    m.showtimes.head shouldBe
      Showtime(
        LocalDateTime.of(2026, 6, 5, 16, 45),
        Some("https://biletyna.pl/film/Diabel-ubiera-sie-u-Prady-2/Warszawa?utm_source=dkswit.com.pl&utm_medium=APIv2&utm_campaign=general"),
        None, List("NAP")
      )
  }

  it should "read the genre badge off the card (and leave it empty when absent)" in {
    byTitle("Diabeł ubiera się u Prady 2").movie.genres shouldBe Seq("Komediodramat")
    byTitle("Zawodowcy").movie.genres                   shouldBe Seq.empty
  }

  // The card's BLUE badge is the language version ("Napisy PL") where the purple
  // one is the genre. Both were read off the same card and only the genre kept,
  // so a subtitled screening looked identical to any other on the badge.
  it should "read the language version off the blue badge, not the genre pill" in {
    byTitle("Diabeł ubiera się u Prady 2").showtimes.map(_.format).distinct shouldBe Seq(List("NAP"))
    // A card with no blue badge stays unmarked rather than inheriting a neighbour's.
    byTitle("Zawodowcy").showtimes.map(_.format).distinct shouldBe Seq(Nil)
  }

  it should "read the director, synopsis, poster and detail page off the card" in {
    val m = byTitle("Diabeł ubiera się u Prady 2")
    m.director          shouldBe Seq("David Frankel")
    m.synopsis.map(_.take(40)) shouldBe Some("Miranda Priestly walczy ze swoją byłą as")
    m.posterUrl         shouldBe Some("https://dkswit.com.pl/app/uploads/2026/05/diabel-prady.jpg")
    m.filmUrl           shouldBe Some("https://dkswit.com.pl/wydarzenia/diabel-ubiera-sie-u-prady-2/")
  }
}
