package clients.kino_jednosc

import clients.tools.ListedFilms.*
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import models.KinoJednosc
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoJednoscClient

import java.time.LocalDateTime

/** Replays the recorded `kinosedziszow.pl` listing + per-film detail pages for
 *  Kino Jedność (Sędziszów Małopolski) through the client — proving the
 *  two-fetch path (listing → detail) recovers discrete dated showtimes that
 *  live only on the detail pages.
 *
 *  Previously scraped from Filmweb, which had silently gone empty for it. */
class KinoJednoscClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val movies = new KinoJednoscClient(new FakeHttpFetch("kino-jednosc")).fetch()

  "KinoJednoscClient" should "return a non-empty, single-cinema film list" in {
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoJednosc)
    all(movies.map(_.showtimes)) should not be empty
  }

  it should "pin a concrete screening read off the film's detail page" in {
    val film = movies.titledLike("władcy wszechświata")
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 12, 17, 15))
  }

  it should "read genres, countries, age, runtime, synopsis and trailer off the film page's info rows" in {
    val film = movies.titledLike("skarpetek")
    film.movie.genres shouldBe Seq("Animacja", "Dla dzieci")
    film.movie.countries shouldBe Seq("Polska", "Portugalia")
    film.movie.runtimeMinutes shouldBe Some(55)
    film.ageRating shouldBe None   // "Od lat: b.o."
    film.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=rlbMGC8txgQ")
    film.synopsis.value should startWith("Najbardziej odlotowi bohaterowie")
    movies.titledLike("objawienia").ageRating.isDefined shouldBe true
  }
}
