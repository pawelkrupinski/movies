package clients.scottcinemas

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{DetailFetchOutcome, FilmDetail, ScrapeHorizon}
import services.cinemas.uk.{ScottCinemasClient, ScottCinemasParser, ScottFilmPage}

import scala.jdk.CollectionConverters.*

/**
 * Replays a REAL captured page of Scott Cinemas Exmouth (`exmouth.scottcinemas.co.uk/nowshowing`, 2026-12-12 at 08:00, the
 * site as rebuilt on 2026-12-09: the "What's on" section only, the head, menus, carousel, footer and icons' `svg`s removed and
 * leading whitespace dropped, nothing else altered). NEVER hits the network.
 */
class ScottCinemasClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-12T08:00:00Z")
  private val today = LocalDate.of(2026, 12, 12)
  private val site  = "https://exmouth.scottcinemas.co.uk"
  private val venue = UkRoster("SavoyScottCinemasExmouth")

  private val queue = new ConcurrentLinkedQueue[String]
  private val counting = new FakeHttpFetch("scott-cinemas") {
    override def get(url: String): String = { queue.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new ScottCinemasClient(counting, site, venue, () => at, counting).fetch()
  private val asked: Seq[String]      = queue.asScala.toSeq
  private val days: Seq[LocalDate]    = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

  "a Scott Cinemas venue" should "read its whole programme off ONE page, never a request for a day" in {
    asked shouldBe Seq(s"$site/nowshowing")
  }

  it should "reach the screenings on sale months past the three weeks the day panels show" in {
    days.min shouldBe today
    days.max shouldBe LocalDate.of(2027, 8, 29)
    days.count(_.isAfter(LocalDate.of(2026, 12, 31))) should be > 5
    days.foreach(ScrapeHorizon.includes(today)(_) shouldBe true)
    films should have size 28
    films.flatMap(_.showtimes) should have size 101
    val ballet = films.find(_.movie.title.startsWith("RBO 26-27: SWAN LAKE")).value
    ballet.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 4, 22, 19, 15))   // British Summer Time: the venue's clock
  }

  it should "give each film once, with every screening of every day, its room, booking page and formats" in {
    films.map(_.movie.title).distinct should have size films.size
    val dune = films.find(_.movie.title == "Dune: Part Three").value
    dune.showtimes should have size 18
    dune.ageRating shouldBe Some("12A")
    dune.posterUrl.value should startWith ("https://www.scottcinemas.co.uk/media/films/")
    val first = dune.showtimes.minBy(_.dateTime)
    first.dateTime shouldBe LocalDateTime.of(2026, 12, 15, 19, 0)
    first.room.value should startWith ("Screen ")
    first.bookingUrl.value should startWith (s"$site/book-now/dune-part-three/")
    val formats = films.flatMap(_.showtimes).flatMap(_.format).distinct
    formats should contain ("Subtitled")
    formats should contain ("AD")
    formats.toSet.subsetOf(Set("Subtitled", "AD", "ATMOS")) shouldBe true
    films.find(_.movie.title == "Hexed").value.showtimes.map(_.dateTime).min shouldBe LocalDateTime.of(2026, 12, 12, 13, 45)
  }

  it should "list a sold-out performance without its booking page" in {
    val nutcracker = films.find(_.movie.title == "RBO 26-27: THE NUTCRACKER").value
    nutcracker.showtimes.map(s => (s.dateTime, s.bookingUrl, s.room)) shouldBe Seq((LocalDateTime.of(2026, 12, 13, 14, 0), None, Some("Screen 2")))
    films.flatMap(_.showtimes).count(_.bookingUrl.isEmpty) shouldBe 1
  }

  it should "keep a synopsis the site cut short for matching only" in {
    val hexed = films.find(_.movie.title == "Hexed").value
    hexed.synopsis shouldBe None
    hexed.synopsisExcerpt.value should startWith ("An impulsive and unconventional teenage girl")
    hexed.posterUrl shouldBe Some("https://www.scottcinemas.co.uk/media/films/4921/yy8pf5z2NyuEFG5gCXPM7gjLkcm.jpg")
    hexed.ageRating shouldBe Some("PG")
  }

  it should "refuse a page that is no longer the Scott Cinemas template" in {
    an [IllegalArgumentException] should be thrownBy ScottCinemasParser.films("<html></html>", site, venue, today)
  }

  it should "name each film's page on the venue's own site, for the detail fetch" in {
    films.find(_.movie.title == "Hexed").value.filmUrl shouldBe Some(s"$site/film/hexed")
    films.flatMap(_.filmUrl).foreach(_ should startWith (s"$site/film/"))
  }

  it should "read the trailer, runtime, genres, synopsis, cast and director off a film's page (a REAL capture of exmouth.scottcinemas.co.uk/film/hexed, 2026-12-12: its head's meta and the film's details, the performances, chrome and scripts removed), one request" in {
    val pageAsked = new ConcurrentLinkedQueue[String]
    val http      = new FakeHttpFetch("scott-cinemas") { override def get(url: String): String = { pageAsked.add(url); super.get(url) } }
    new ScottCinemasClient(http, site, venue, () => at, http).fetchDetail(s"$site/film/hexed") match {
      case DetailFetchOutcome.Fetched(detail) => detail shouldBe FilmDetail(
          synopsis       = Some("An impulsive and unconventional teenage girl named Billie discovers secret magical abilities which, once unleashed, hurtle her into a spectacle-filled journey out of suburbia and into a vast witch realm called Hexe. Forced to team up with her cautious mother, Alice, they uncover family mysteries that could change the world of witches forever."),
          cast           = Seq("Hailee Steinfeld", "Rashida Jones", "Tracey Ullman", "Stephen Fry", "Jodie Foster", "Walton Goggins", "Alan Tudyk", "Emilie-Claire Barlow"),
          director       = Seq("Jason Hand", "Fawn Veerasunthorn"),
          runtimeMinutes = Some(109),
          genres         = Seq("Adventure", "Animation", "Family", "Fantasy"),
          trailerUrl     = Some("https://www.youtube.com/embed/mtC4sjABZNw"))
      case other                              => fail(s"expected the page, got $other")
    }
    pageAsked.asScala.toSeq shouldBe Seq(s"$site/film/hexed")
    ScottFilmPage.parse("<html><body></body></html>") shouldBe FilmDetail()
  }

  it should "ask for no page off its own site: the flicks.co.uk link a listing kept from the retired source" in {
    val http = new FakeHttpFetch("scott-cinemas") { override def get(url: String): String = throw new java.io.IOException(s"asked for $url") }
    new ScottCinemasClient(http, site, venue, () => at, http).fetchDetail("https://www.flicks.co.uk/movie/verity/") shouldBe DetailFetchOutcome.Fetched(FilmDetail())
  }

  it should "read a film's page once for every Scott venue, at the one host, through the shared cache" in {
    val pageAsked = new ConcurrentLinkedQueue[String]
    val shared    = new _root_.tools.CachingDetailFetch(new FakeHttpFetch("scott-cinemas") { override def get(url: String): String = { pageAsked.add(url); super.get(url) } }, scala.concurrent.duration.DurationInt(2).hours, maintenance = java.util.concurrent.ForkJoinPool.commonPool())
    val details = Seq("exmouth", "sidmouth", "barnstaple").map { town =>
      val origin = s"https://$town.scottcinemas.co.uk"
      new ScottCinemasClient(counting, origin, venue, () => at, shared).fetchFilmDetail(s"$origin/film/hexed").value
    }
    details.map(_.trailerUrl).distinct shouldBe Seq(Some("https://www.youtube.com/embed/mtC4sjABZNw"))
    pageAsked.asScala.toSeq shouldBe Seq(s"$site/film/hexed")   // the reading host, once
  }
}
