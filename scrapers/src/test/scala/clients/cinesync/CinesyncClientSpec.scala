package clients.cinesync

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{CinesyncClient, CinesyncParser}

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of The Oxford Cinema & Cafe (`www.oxfordcinema.co.uk`, a CINEsync site, 2026-12-03 evening:
 * the sitemap and each of its nine film pages) and one film page of Lumiere Romford (`www.lumiereromford.com`, whose
 * screenings run through the clock change). Each film page is cut to its JSON-LD blocks, the only part the parser reads
 * (the Next.js shell and its payload dropped, nothing else altered). NEVER hits the network.
 */
class CinesyncClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-03T10:00:00Z")
  private val today = LocalDate.of(2026, 12, 3)
  private val site  = "https://www.oxfordcinema.co.uk"

  private val queue = new ConcurrentLinkedQueue[String]
  private val counting = new FakeHttpFetch("cinesync") {
    override def get(url: String): String = { queue.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new CinesyncClient(counting, site, UkRoster("TheOxfordCinemaCafe"), () => at).fetch()
  private val asked: Seq[String]      = queue.asScala.toSeq

  "a CINEsync venue" should "read its sitemap and one page for each film, never a request for a day" in {
    asked.head shouldBe s"$site/sitemap.xml"
    asked.tail shouldBe CinesyncParser.moviePaths(counting.get(s"$site/sitemap.xml")).map(site + _)
    asked.tail should have size 9
    asked.tail.foreach(_ should include ("/movies/"))
  }

  it should "give each film once with every screening its page lists, event cinema months ahead included" in {
    films.map(_.movie.title).distinct should have size films.size
    films should have size 9
    val days = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate)
    days.min shouldBe today
    days.max shouldBe LocalDate.of(2026, 12, 25)
    val avengers = films.find(_.movie.title == "Avengers: Doomsday").value
    avengers.showtimes.map(_.dateTime.toLocalDate).distinct.size should be > 5
    avengers.showtimes.minBy(_.dateTime).dateTime shouldBe LocalDateTime.of(2026, 12, 16, 19, 30)
  }

  it should "carry the film facts and the screening's room and booking page" in {
    val focker = films.find(_.movie.title == "Focker In-Law").value
    focker.movie.runtimeMinutes shouldBe Some(105)
    focker.movie.genres shouldBe Seq("Comedy", "Romance")
    focker.movie.releaseYear shouldBe Some(2026)
    focker.ageRating shouldBe Some("12A")
    focker.filmUrl shouldBe Some(s"$site/movies/focker-in-law-2026")
    focker.posterUrl.value should startWith ("https://oxfordcinema.static.cinesync.io/")
    focker.synopsis should not be empty
    val first = focker.showtimes.minBy(_.dateTime)
    first.dateTime shouldBe LocalDateTime.of(2026, 12, 4, 20, 45)
    first.room shouldBe Some("Screen 2")
    first.bookingUrl shouldBe Some(s"$site/movies/focker-in-law-2026/showtimes/2026-12-04?location=oxford-cinema")
  }

  it should "carry the people, country, year and trailer a film page names" in {
    val url  = "https://www.lumiereromford.com/movies/die-hard-1988"
    val hard = CinesyncParser.film(counting.get(url), url, UkRoster("LumiereRomford"), today).value
    hard.movie.title shouldBe "Die Hard"
    hard.movie.runtimeMinutes shouldBe Some(152)
    hard.movie.releaseYear shouldBe Some(1988)
    hard.movie.countries shouldBe Seq("USA")
    hard.director shouldBe Seq("John McTiernan")
    hard.cast should contain ("Bruce Willis")
    hard.ageRating shouldBe Some("15")
    hard.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=jaJuwKCmJbY")
    hard.showtimes.head.room shouldBe Some("Screen 7")
    hard.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 3, 20, 15)
  }

  it should "tell the venue's wall clock through the clock change, whatever the offset the page writes" in {
    val page = counting.get("https://www.lumiereromford.com/movies/baby-classes-basking-babies")
    val film = CinesyncParser.film(page, "https://www.lumiereromford.com/movies/baby-classes-basking-babies", UkRoster("LumiereRomford"), today).value
    val clocks = film.showtimes.map(_.dateTime)
    clocks.map(_.toLocalTime).distinct shouldBe Seq(java.time.LocalTime.of(10, 0))   // 10:00 on the wall, written 10:00Z in winter and 10:00+01:00 in summer
    clocks.max shouldBe LocalDateTime.of(2027, 4, 30, 10, 0)
  }

  it should "leave out a film with nothing on sale and a screening past the horizon" in {
    val page = counting.get(s"$site/movies/focker-in-law-2026")
    CinesyncParser.film(page, s"$site/movies/focker-in-law-2026", UkRoster("TheOxfordCinemaCafe"), LocalDate.of(2027, 1, 1)) shouldBe None
    CinesyncParser.film(page, s"$site/movies/focker-in-law-2026", UkRoster("TheOxfordCinemaCafe"), LocalDate.of(2024, 11, 1)) shouldBe None
  }

  it should "refuse a sitemap or film page that is no longer the CINEsync template" in {
    an [IllegalArgumentException] should be thrownBy CinesyncParser.moviePaths("<html></html>")
    an [IllegalStateException] should be thrownBy CinesyncParser.film("<html></html>", s"$site/movies/x", UkRoster("TheOxfordCinemaCafe"), today)
  }

  // 2026-12-04 captures of the Rio Burnham-on-Crouch's site (`www.rioburnham.co.uk`): its sitemap and four of its eleven film pages, each cut like the Oxford's.
  "the Rio Burnham-on-Crouch" should "read its films off the sitemap and film pages, to the last screening it sells" in {
    val rio = new CinesyncClient(new FakeHttpFetch("cinesync"), "https://www.rioburnham.co.uk", UkRoster("RioBurnhamOnCrouch"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
    rio should have size 4
    rio.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be >= LocalDate.of(2026, 12, 20)
  }
}
