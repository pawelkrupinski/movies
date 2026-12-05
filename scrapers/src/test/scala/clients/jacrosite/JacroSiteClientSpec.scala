package clients.jacrosite

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.JacroSiteClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of three cinemas on their own Jacro-plugin sites (2026-12-05; scripts, styles, comments and the
 * site's header and footer removed, the full-schedule answer cut to the films below, nothing else altered): East Coast Cinema
 * Lowestoft (`eastcoastcinema.co.uk`: Ebenezer, Hexed, Violent Night 2), Strand Arts Centre Belfast (`strandartscentre.com`:
 * White Christmas, Elf, a projection workshop) and The Avenue Minehead (`sandbcinemas.co.uk/minehead`: Hexed, Focker-in-Law,
 * whose AJAX address sits at the host's root). NEVER hits the network.
 */
class JacroSiteClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-05T09:00:00Z")

  private def read(origin: String, venue: String): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("jacro-sites") {
      override def get(url: String): String = { asked.add(url); super.get(url) }
      override def post(url: String, body: String, contentType: String): String = { asked.add(s"POST $url"); super.post(url, body, contentType) }
    }
    (new JacroSiteClient(http, origin, UkRoster(venue), () => at).fetch(), asked.asScala.toSeq)
  }

  private val (eastCoast, eastCoastAsked) = read("https://eastcoastcinema.co.uk", "EastCoastCinemaLowestoft")
  private val (strand, strandAsked)       = read("https://strandartscentre.com", "StrandArtsCentreBelfast")
  private val (avenue, avenueAsked)       = read("https://sandbcinemas.co.uk/minehead", "TheAvenueCinemaMinehead")

  "a Jacro-plugin site" should "be read as its home page, the plugin's full schedule and each film's page, never a request for a day" in {
    eastCoastAsked shouldBe Seq(
      "https://eastcoastcinema.co.uk/", "POST https://eastcoastcinema.co.uk/wp-admin/admin-ajax.php",
      "https://eastcoastcinema.co.uk/east-coast-cinema/film/701/ebenezer", "https://eastcoastcinema.co.uk/east-coast-cinema/film/705/hexed",
      "https://eastcoastcinema.co.uk/east-coast-cinema/film/707/violent-night-2")
    avenueAsked.take(2) shouldBe Seq("https://sandbcinemas.co.uk/minehead/", "POST https://sandbcinemas.co.uk/wp-admin/admin-ajax.php")
    strandAsked should have size 5
  }

  it should "give each film once with every screening on its page, to the end of the programme" in {
    eastCoast.map(_.movie.title) shouldBe Seq("Ebenezer", "Hexed", "Violent Night 2")
    val ebenezer = eastCoast.head
    ebenezer.filmUrl.value shouldBe "https://eastcoastcinema.co.uk/east-coast-cinema/film/701/ebenezer"
    ebenezer.showtimes.map(_.dateTime.toLocalDate).distinct.size should be > 3
    ebenezer.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 10, 10)
    ebenezer.showtimes.head.bookingUrl.value shouldBe "https://eastcoastcinema.co.uk/east-coast-cinema/booknow/45722"
    ebenezer.showtimes.map(_.bookingUrl.value).distinct should have size ebenezer.showtimes.size
  }

  it should "carry the screen a screening's popup states" in {
    eastCoast.head.showtimes.head.room.value shouldBe "Screen 3"
    avenue.flatMap(_.showtimes).flatMap(_.room).toSet should not be empty
  }

  it should "carry the facts a film's page states: synopsis, rating, runtime, genre, poster and trailer" in {
    val ebenezer = eastCoast.head
    ebenezer.synopsis.value should startWith("An elderly miser embarks on a supernatural journey")
    ebenezer.ageRating.value shouldBe "12A"
    ebenezer.movie.runtimeMinutes shouldBe Some(115)
    ebenezer.movie.genres shouldBe Seq("Family")
    ebenezer.posterUrl.value should startWith("https://cdn.taposapp.com/poster/")
    ebenezer.trailerUrl.value should include("youtube.com/embed/l_Ozo1xUgbU")
  }

  it should "keep a release date as the latest year the film can be from, never as its year" in {
    eastCoast.head.movie.releaseYear shouldBe None
    eastCoast.head.movie.releaseYearUpperBound shouldBe Some(2026)
  }

  it should "credit a director and cast a page separates with bars or commas (The Avenue's Hexed)" in {
    val hexed = avenue.find(_.movie.title == "Hexed").value
    hexed.director shouldBe Seq("Jason Hand", "Fawn Veerasunthorn")
    hexed.cast shouldBe Seq("Hailee Steinfeld", "Rashida Jones", "Jodie Foster")
    hexed.movie.genres shouldBe empty   // "None": the venue filled in no genre
    hexed.movie.runtimeMinutes shouldBe Some(109)
  }

  it should "read a 12-hour time button (Strand's 1:30 pm) and keep an event with a bare title" in {
    val christmas = strand.find(_.movie.title.startsWith("Silver Screenings")).value
    christmas.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 10, 13, 30))
    christmas.ageRating.value shouldBe "U"
    christmas.trailerUrl shouldBe None   // the page prints "http://None" behind a hidden button
    christmas.movie.genres shouldBe Seq("Musical")
    strand.map(_.movie.title).distinct should have size strand.size
  }
}
