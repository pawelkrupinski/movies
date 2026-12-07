package clients.kingslynn

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{KingsLynnCornExchangeClient, KingsLynnCornExchangeParser}

import scala.jdk.CollectionConverters.*

/**
 * The King's Lynn Corn Exchange, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-07): the
 * what's-on list's two pages (cut to the eight cards read here, the second keeping its end marker) and those eight event pages with
 * their styles and scripts removed. NEVER hits the network.
 */
class KingsLynnCornExchangeSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://kingslynncornexchange.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("kings-lynn-corn-exchange") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
    override def post(url: String, body: String, contentType: String): String = { asked.add(s"POST $url $body $contentType"); super.post(url, body, contentType) }
  }
  private val cinema = UkRoster("CornExchangeCinemaKingSLynn")
  private def client(now: String) = new KingsLynnCornExchangeClient(http, base, cinema, () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Corn Exchange's site" should "be the list's pages until the one that ends it, then one page an event, never a request a day" in {
    val form = "application/x-www-form-urlencoded"
    asked.asScala.toSeq.sorted shouldBe Seq(
      s"POST $base/umbraco/Surface/EventsSurface/GetFilteredEvents offset=0&department=Cinema&venue=&dateRange=&size=21&groupInMonth=true $form",
      s"POST $base/umbraco/Surface/EventsSurface/GetFilteredEvents offset=1&department=Cinema&venue=&dateRange=&size=21&groupInMonth=true $form",
      s"$base/cinema/whats-on/event/andre-rieu-s-2026-christmas-concert-let-it-snow/",
      s"$base/cinema/whats-on/event/behemoth/",
      s"$base/cinema/whats-on/event/focker-in-law/",
      s"$base/cinema/whats-on/event/hexed/",
      s"$base/cinema/whats-on/event/nt-live-hay-fever/",
      s"$base/cinema/whats-on/event/rbo-cos%C3%AC-fan-tutte/",
      s"$base/cinema/whats-on/event/rbo-goetterdaemmerung/",
      s"$base/cinema/whats-on/event/the-cat-in-the-hat/").sorted
  }

  it should "give every event of both list pages, an accented slug included" in {
    films.map(_.movie.title).sorted shouldBe Seq("Andre Rieu’s 2026 Christmas Concert: Let it Snow", "Behemoth!", "Focker In-Law", "Hexed", "NT Live: Hay Fever", "RBO: Così Fan Tutte", "RBO: Götterdämmerung", "The Cat in the Hat")
  }

  it should "give every screening of an event with its screen and its own booking page, a day with no year placed in the right one" in {
    val behemoth = film("Behemoth!")
    behemoth.showtimes should have size 7
    behemoth.showtimes.map(_.dateTime).head shouldBe LocalDateTime.of(2026, 12, 7, 16, 30)
    behemoth.showtimes.map(_.dateTime).last shouldBe LocalDateTime.of(2026, 12, 10, 19, 45)
    behemoth.showtimes.flatMap(_.room).distinct shouldBe Seq("Cinema - Screen 1")
    behemoth.showtimes.head.bookingUrl.value shouldBe "https://uk.web.patrontools.com/_KLCE/Sections/Choose?prod_id=3Z2&perf_id=4"
    film("NT Live: Hay Fever").showtimes.map(_.dateTime) should contain (LocalDateTime.of(2027, 1, 14, 19, 0))
  }

  it should "give the certificate, synopsis, poster and event page" in {
    val behemoth = film("Behemoth!")
    behemoth.ageRating shouldBe Some("15")
    behemoth.synopsis.value should startWith ("Follows a musician from a family of musicians")
    behemoth.posterUrl.value should startWith (s"$base/media/6980/")
    behemoth.filmUrl.value shouldBe s"$base/cinema/whats-on/event/behemoth/"
    film("Focker In-Law").ageRating shouldBe Some("12A")
    film("The Cat in the Hat").ageRating shouldBe Some("PG")
  }

  it should "read a running time only when it is the film's own: 'approx 2hrs + ads' is the slot" in {
    film("Hexed").movie.runtimeMinutes shouldBe Some(103)
    film("Behemoth!").movie.runtimeMinutes shouldBe None
    film("The Cat in the Hat").movie.runtimeMinutes shouldBe None
    films.map(f => (f.movie.releaseYear, f.movie.releaseYearUpperBound)).distinct shouldBe Seq((None, None))
  }

  it should "leave out the screenings before the day it is asked on and the events left with none" in {
    val later = client("2026-12-10T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 10)
    later.map(_.movie.title) should contain ("Hexed")
    later.map(_.movie.title) should not contain "Andre Rieu’s 2026 Christmas Concert: Let it Snow"
  }

  it should "end a list at its end marker or an empty page, and fail on an event page with no title" in {
    KingsLynnCornExchangeParser.endsList("""<div class="theEnd"></div>""") shouldBe true
    KingsLynnCornExchangeParser.endsList("") shouldBe true
    an[IllegalArgumentException] should be thrownBy KingsLynnCornExchangeParser.event("<html>maintenance</html>", base, base, cinema, LocalDate.of(2026, 12, 7))
  }
}
