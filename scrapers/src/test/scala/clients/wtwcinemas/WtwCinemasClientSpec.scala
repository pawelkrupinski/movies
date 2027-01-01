package clients.wtwcinemas

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.ScrapeHorizon
import services.cinemas.uk.{JacroCinemaId, WtwCinemasClient, WtwCinemasParser}

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of WTW Cinemas' Regal Wadebridge (`wtwcinemas.co.uk/wadebridge`, 2026-12-03 evening): the
 * cinema-id and date filter of its what's-on page (the rest of the page removed) and the plugin's full-schedule answer to
 * `admin-ajax.php`, untouched. NEVER hits the network.
 */
class WtwCinemasClientSpec extends AnyFlatSpec with Matchers with OptionValues with org.scalatest.LoneElement {

  private val at    = Instant.parse("2026-12-03T23:10:00Z")
  private val today = LocalDate.of(2026, 12, 3)
  private val site  = "https://wtwcinemas.co.uk/wadebridge"
  private val venue = UkRoster("WTWRegalWadebridge")

  private val gets  = new ConcurrentLinkedQueue[String]
  private val posts = new ConcurrentLinkedQueue[String]
  private val counting = new FakeHttpFetch("wtw-cinemas") {
    override def get(url: String): String = { gets.add(url); super.get(url) }
    override def post(url: String, body: String, contentType: String): String = { posts.add(s"$url $body $contentType"); super.post(url, body, contentType) }
  }
  private val films: Seq[CinemaMovie] = new WtwCinemasClient(counting, site, venue, () => at).fetch()
  private val days: Seq[LocalDate]    = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

  "a WTW Cinemas venue" should "read its cinema id and then its full schedule: two requests, never one for a day or a film" in {
    gets.asScala.toSeq shouldBe Seq(s"$site/whats-on/")
    posts.asScala.toSeq shouldBe Seq(s"$site/wp-admin/admin-ajax.php action=jacro_filter_result&film_date=moredates&film_type=Now%20Showing&cinema_id=3 application/x-www-form-urlencoded")
    WtwCinemasParser.cinemaId(counting.get(s"$site/whats-on/")) shouldBe JacroCinemaId("3")
  }

  it should "reach the screenings on sale months past the week the page prints" in {
    days.min shouldBe today.plusDays(1)   // every performance of today has passed at 23:10
    days.max shouldBe LocalDate.of(2027, 8, 29)
    days.count(_.isAfter(LocalDate.of(2027, 1, 31))) should be > 5
    days.foreach(ScrapeHorizon.includes(today)(_) shouldBe true)
  }

  it should "give each film once with every screening, its room, booking page and formats" in {
    films.flatMap(_.filmUrl).distinct should have size films.size
    val avengers = films.find(_.movie.title == "Avengers: Doomsday").value
    avengers.movie.runtimeMinutes shouldBe Some(151)
    avengers.ageRating shouldBe Some("12A")
    avengers.cast should contain ("Robert Downey Jr.")
    avengers.cast.size should be > 1
    all(avengers.cast) should not include ","
    avengers.filmUrl.value should startWith (s"$site/film/")
    avengers.synopsis should not be empty
    avengers.posterUrl.value should startWith ("http")
    val first = avengers.showtimes.minBy(_.dateTime)
    first.dateTime shouldBe LocalDateTime.of(2026, 12, 16, 15, 45)
    first.room shouldBe Some("Screen 1")
    first.bookingUrl.value should startWith (s"$site/booknow/")
    first.format should contain allOf ("2D", "Laser")
    films.flatMap(_.showtimes).flatMap(_.format) should contain ("Subtitled")
  }

  it should "leave out a performance that has passed and keep a long synopsis the card cut for matching only" in {
    val hexed = films.find(_.movie.title == "Hexed").value
    hexed.showtimes should have size 7   // eight performances, today's has passed
    hexed.showtimes.map(_.dateTime).min should be >= LocalDateTime.of(2026, 12, 4, 0, 0)
    hexed.synopsis shouldBe None
    hexed.synopsisExcerpt.value should startWith ("An impulsive and unconventional teenage girl")
    films.find(_.movie.title == "The Odyssey (with subtitles)") shouldBe None   // its one performance has passed
  }

  it should "refuse a page or answer that is no longer the WTW plugin's" in {
    (the [IllegalStateException] thrownBy WtwCinemasParser.cinemaId("<html></html>")).getMessage should include ("no 'cinema_id' on the WTW what's-on page")
    (the [IllegalStateException] thrownBy WtwCinemasParser.films("""{"x":1}""", site, venue, today)).getMessage should include ("no 'html' in the WTW full-schedule answer")
    (the [IllegalArgumentException] thrownBy WtwCinemasParser.films("""{"html":"<p>no films</p>"}""", site, venue, today)).getMessage should include ("no 'poster-case' in the WTW full schedule of " + site)
  }

  // Shapes the captured week never shows: an empty poster src, a zero runtime, blank cast entries, a booking link that is not a booknow page.
  it should "drop an empty poster, a zero runtime and blank cast names, and list a screening whose link is no booknow page without one" in {
    val card = """<div class="poster-case"><a class="poster-img" href="https://x.test/film/1"><img class="poster-img" src=""><span class="poster-title">Odd</span></a>
      <div class="running-time"><ul><li><strong>Running Time:</strong> 0 minutes</li><li><strong>Starring:</strong> Ann Lee, ,Bo Ray</li></ul></div>
      <span class="firstdateshow">04 December 2026</span>
      <div class="singlefilmperfs"><div class="perfbtn"><a href="https://x.test/elsewhere">19:30</a><ul class="hiddenbox-items"><li>Start time:<span>19:30</span></li></ul></div></div></div>"""
    val odd = WtwCinemasParser.films(play.api.libs.json.Json.obj("html" -> card).toString, site, venue, today).loneElement
    odd.posterUrl shouldBe None
    odd.movie.runtimeMinutes shouldBe None
    odd.cast shouldBe Seq("Ann Lee", "Bo Ray")
    odd.showtimes.loneElement.bookingUrl shouldBe None
  }
}
