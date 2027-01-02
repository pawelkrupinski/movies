package clients.jacrosite

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{JacroSiteClient, JacroSiteParser}

import scala.jdk.CollectionConverters.*
import scala.util.Success

/**
 * Replays REAL captured pages of three cinemas on their own Jacro-plugin sites (2026-12-05; scripts, styles, comments and the
 * site's header and footer removed, the full-schedule answer cut to the films below, nothing else altered): East Coast Cinema
 * Lowestoft (`eastcoastcinema.co.uk`: Ebenezer, Hexed, Violent Night 2), Strand Arts Centre Belfast (`strandartscentre.com`:
 * White Christmas, Elf, a projection workshop) and The Avenue Minehead (`sandbcinemas.co.uk/minehead`: Hexed, Focker-in-Law,
 * whose AJAX address sits at the host's root). NEVER hits the network.
 */
class JacroSiteClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-05T09:00:00Z")

  private def read(origin: String, venue: String, answerFails: Boolean = false, pages: String = "jacro-sites"): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch(pages) {
      override def get(url: String): String = { asked.add(url); super.get(url) }
      override def post(url: String, body: String, contentType: String): String = {
        asked.add(s"POST $url")
        if answerFails then throw new java.io.IOException(s"HTTP 500 for $url") else super.post(url, body, contentType)   // Brecon and Abergavenny's plugin: a PHP critical error
      }
    }
    (new JacroSiteClient(http, origin, UkRoster(venue), () => at).fetch(), asked.asScala.toSeq)
  }

  private val (eastCoast, eastCoastAsked) = read("https://eastcoastcinema.co.uk", "EastCoastCinemaLowestoft")
  private val (strand, strandAsked)       = read("https://strandartscentre.com", "StrandArtsCentreBelfast")
  private val (avenue, avenueAsked)       = read("https://sandbcinemas.co.uk/minehead", "TheAvenueCinemaMinehead")
  private val (stag, stagAsked)           = read("https://stagsevenoaks.co.uk", "StagSevenoaks")
  private val (cinemac, cinemacAsked)     = read("https://cinemac.org.uk", "CinemacMacclesfield")
  private val (cinderford, _)               = read("https://cinderpal.com", "PalaceCinemaCinderford")
  private val (westway, westwayAsked)     = read("https://sandbcinemas.co.uk/frome", "WestwayCinemaFrome")
  private val (burnham, burnhamAsked)   = read("https://sandbcinemas.co.uk/burnham", "RitzBurnhamOnSea")
  private val (brecon, breconAsked)       = read("https://coliseumbrecon.co.uk", "ColiseumCinemaBrecon", answerFails = true)
  private val (abergavenny, abergavennyAsked) = read("https://abergavennycinema.co.uk", "BakerStreetCinemaAbergavenny", answerFails = true)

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

  "the Stag Sevenoaks" should "print its days month first and its trailer link with the title attribute run into it" in {
    stag.map(_.movie.title) shouldBe Seq("André Rieu’s 2026 Christmas Concert: Let it Snow", "Hexed")
    val hexed = stag.last
    hexed.showtimes should have size 10
    hexed.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 16, 30)
    hexed.showtimes.head.room.value shouldBe "Screen 2"
    hexed.showtimes.last.dateTime shouldBe LocalDateTime.of(2026, 12, 10, 16, 30)
    hexed.trailerUrl.value shouldBe "https://www.youtube.com/embed/UzCSjtS8RgU?si=CCSSjIgCj-H3Va45"
    hexed.ageRating.value shouldBe "PG"   // the page's certificate badge: the facts list shows a picture
    hexed.movie.runtimeMinutes shouldBe Some(109)
    stagAsked.take(2) shouldBe Seq("https://stagsevenoaks.co.uk/", "POST https://stagsevenoaks.co.uk/wp-admin/admin-ajax.php")
  }

  "Cinemac Macclesfield and the Palace Cinderford" should "read the venue's films, genre, runtime, credits and the screen each time names" in {
    cinemacAsked.take(2) shouldBe Seq("https://cinemac.org.uk/", "POST https://cinemac.org.uk/wp-admin/admin-ajax.php")
    cinemac.map(_.movie.title) shouldBe Seq("Hexed", "Focker-In-Law")
    cinemac.head.movie.genres shouldBe Seq("Childrens Action")
    cinemac.last.ageRating.value shouldBe "12A"
    cinemac.head.showtimes.head.room.value shouldBe "Screen 1"
    val ebenezer = cinderford.find(_.movie.title == "Ebenezer").value
    ebenezer.director shouldBe Seq("Ti West")
    ebenezer.cast shouldBe Seq("Johnny Depp", "Rupert Grint", "Daisy Ridley")
    ebenezer.movie.genres shouldBe Seq("Fantasy")
    ebenezer.movie.releaseYear shouldBe None
    ebenezer.movie.releaseYearUpperBound shouldBe Some(2026)
    ebenezer.showtimes should have size 3
  }

  "the Palace Cinderford with nothing on sale (captured 2027-01-02)" should "read as an empty programme, from the plugin's answer and from the home page alike" in {
    read("https://cinderpal.com", "PalaceCinemaCinderford", pages = "jacro-sites-no-films")._1 shouldBe empty
    read("https://cinderpal.com", "PalaceCinemaCinderford", answerFails = true, pages = "jacro-sites-no-films")._1 shouldBe empty
  }

  "a Jacro page with neither a film link nor the plugin's word that there is none" should "fail the scrape" in {
    an[IllegalArgumentException] should be thrownBy JacroSiteParser.filmUrls(Success("""{"html":"<div></div>"}"""), home = "<p>Welcome</p>")
  }

  "Westway Frome, a site of the Avenue's multisite" should "read through the host's one admin-ajax address with its own cinema id" in {
    westwayAsked.take(2) shouldBe Seq("https://sandbcinemas.co.uk/frome/", "POST https://sandbcinemas.co.uk/wp-admin/admin-ajax.php")
    westway.map(_.movie.title) shouldBe Seq("The Cat in the Hat", "Hexed")
    westway.head.showtimes should have size 10
    westway.head.director shouldBe Seq("Erica Rivinoja", "Alessandro Carloni")
    westway.head.trailerUrl.value shouldBe "https://www.youtube.com/embed/tkZpcypT8Z4"
  }

  "the Coliseum Brecon and Baker Street Abergavenny, whose plugin answers the schedule with a server error" should "read the films the home page lists, each film's page giving every screening" in {
    breconAsked shouldBe Seq(
      "https://coliseumbrecon.co.uk/", "POST https://coliseumbrecon.co.uk/wp-admin/admin-ajax.php", "https://coliseumbrecon.co.uk/coliseum-cinema/film/333/avengers-doomsday",
      "https://coliseumbrecon.co.uk/coliseum-cinema/film/334/focker-inlaw", "https://coliseumbrecon.co.uk/coliseum-cinema/film/332/ebenezer")
    brecon.map(_.movie.title) shouldBe Seq("Avengers: Doomsday", "Focker In-Law", "Ebenezer")
    abergavenny.map(_.movie.title) shouldBe brecon.map(_.movie.title)
    abergavennyAsked.drop(2).forall(_.startsWith("https://abergavennycinema.co.uk/baker-street-cinema/film/")) shouldBe true
    brecon.head.showtimes.map(_.dateTime.toLocalDate.toString) shouldBe Seq("2026-12-16", "2026-12-17")   // an advance booking, a fortnight on
    brecon.head.ageRating.value shouldBe "12A"   // the page's certificate badge: the facts list shows a picture
    brecon.head.movie.runtimeMinutes shouldBe Some(165)
    brecon.head.movie.releaseYear shouldBe None
    brecon.head.movie.releaseYearUpperBound shouldBe Some(2026)
    abergavenny.last.showtimes.head.room.value shouldBe "RED SCREEN"
  }

  "the Ritz Burnham-on-Sea, the S&B group's fourth site on the Avenue's multisite" should "be read through its own cinema id, one page a film" in {
    burnhamAsked.take(2) shouldBe Seq("https://sandbcinemas.co.uk/burnham/", "POST https://sandbcinemas.co.uk/wp-admin/admin-ajax.php")
    burnhamAsked.drop(2).map(_.split('/').takeRight(2).head) shouldBe Seq("2306", "2301", "2308")
    burnham.map(_.movie.title).toSet shouldBe Set("Ebenezer", "Hexed", "The Cat in the Hat")
    burnham.foreach { film =>
      film.showtimes should not be empty
      film.showtimes.map(_.bookingUrl.value).forall(_.startsWith("https://sandbcinemas.co.uk/the-ritz-cinema-burnham-on-sea/booknow/")) shouldBe true
      film.cinema shouldBe UkRoster("RitzBurnhamOnSea")
    }
  }
}
