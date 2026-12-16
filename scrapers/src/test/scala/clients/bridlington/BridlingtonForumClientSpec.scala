package clients.bridlington

import java.time.{Instant, LocalDateTime}

import clients.tools.AskedHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.BridlingtonForumClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of the Forum Bridlington (2026-12-05; scripts, styles and comments removed): its `/cinema` page cut
 * to five film cards (Hexed, Ebenezer, Dune Part 3 and a CBeebies panto on sale; Onslaught with no ticket link), the film pages of
 * those five, and the box office's `start` page cut to those films' blocks and the Bowling block, itself cut to two days.
 * NEVER hits the network.
 */
class BridlingtonForumClientSpec extends AnyFlatSpec with Matchers with OptionValues with _root_.clients.tools.FilmsByTitle {

  private val at     = Instant.parse("2026-12-05T09:00:00Z")
  private val http  = new AskedHttpFetch("bridlington-forum")
  private val asked = http.asked
  protected val films: Seq[CinemaMovie] = new BridlingtonForumClient(http, "https://www.bridforum.com", UkRoster("ForumBridlington"), () => at).fetch()

  "the Forum Bridlington" should "fetch from its own site and the box office's" in {
    new BridlingtonForumClient(http, "https://www.bridforum.com", UkRoster("ForumBridlington"), () => at).scrapeHosts shouldBe
      Set("www.bridforum.com", "eu.internet-ticketing.com")
  }

  it should "read its cinema page, the box office's start page once and the page of each film on sale, never a request for a day" in {
    val requests = asked.asScala.toSeq
    requests.take(2) shouldBe Seq("https://www.bridforum.com/cinema", "https://eu.internet-ticketing.com/sales/FORBRI/start")
    requests.drop(2) should contain theSameElementsAs Seq("hexed-pg", "ebenezer-pg", "dune-part-3-12a", "cbebbies-panto-2026-treasure-island-u").map("https://www.bridforum.com/movies/" + _)
    requests.distinct shouldBe requests
  }

  it should "list the films with screenings on sale and none of the bowling alley's sessions or a film with no ticket link" in {
    films.map(_.movie.title) should contain theSameElementsAs Seq("Hexed", "Ebenezer", "Dune Part 3", "Cbebbies Panto 2026: Treasure Island")
    films.map(_.movie.title) should not contain "Onslaught"
    films.map(_.movie.title) should not contain "Bowling"
  }

  it should "give every screening the box office sells, the days past the first week included" in {
    val hexed = film("Hexed")
    hexed.showtimes should have size 14
    hexed.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 10, 15)
    hexed.showtimes.head.bookingUrl.value shouldBe "https://eu.internet-ticketing.com/sales/FORBRI/book?perfcode=49263"
    film("Dune Part 3").showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 15, 19, 0)
    films.flatMap(_.showtimes).map(_.bookingUrl.value).distinct should have size films.flatMap(_.showtimes).size
  }

  it should "carry the facts a card and a film page state: certificate, poster, trailer, credits and synopsis" in {
    val dune = film("Dune Part 3")
    dune.ageRating.value shouldBe "12A"
    dune.posterUrl.value should startWith("https://cdn.prod.website-files.com/")
    dune.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=NdvqHc56lE0"
    dune.director shouldBe Seq("Denis Villeneuve")
    dune.cast shouldBe Seq("Florence Pugh", "Robert Pattinson", "Rebecca Ferguson", "Anya Taylor-Joy", "Zendaya")
    dune.synopsis.value should startWith("Nearly two decades after he seized control of the Imperium")
    dune.filmUrl.value shouldBe "https://www.bridforum.com/movies/dune-part-3-12a"
    dune.movie.releaseYear shouldBe None
  }

  it should "read a dotted director line, and no trailer from a search link" in {
    film("Hexed").director shouldBe Seq("Jason Hand", "Josie Trinidad", "Fawn Veerasunthorn")
    film("Hexed").trailerUrl shouldBe None   // the card's play button is a Bing search; the page has none of its own
    film("Cbebbies Panto 2026: Treasure Island").director shouldBe empty   // the venue's "TBC"
  }
}
