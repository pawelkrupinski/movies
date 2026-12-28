package clients.veezisessions

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.VeeziSessionsClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured Veezi sessions pages (2026-12-05; scripts, styles, comments and the by-date panel removed, the by-film
 * panel cut to the films below, nothing else altered): Cinemarsh at the Marsh Academy (Disney's Hexed, Ebenezer), the Gateway
 * Ross-on-Wye (Andre Rieu's concert with a sold-out session, Elf, The Polar Express) and the three Zeffirellis Ambleside sites,
 * Zeffirellis Main, Fellinis and Zeffs by the Park. NEVER hits the network.
 */
class VeeziSessionsClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at     = Instant.parse("2026-12-05T09:00:00Z")
  private val origin = "https://ticketing.eu.veezi.com"

  private def read(tokens: String, venue: String): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("veezi-sessions") {
      override def get(url: String): String = { asked.add(url); super.get(url) }
    }
    (new VeeziSessionsClient(http, origin, tokens, UkRoster(venue), () => at).fetch(), asked.asScala.toSeq)
  }

  private val marsh                      = "h4vz0kx6psvp67fk3d8s3175fw"
  private val gatewayToken               = "8m5mjt7qktk3rm7rn58bpvqm8m"
  private val zeffirellisTokens          = "tmXGcJSozkuxxsrBX8TcaA==,+dYYSiUw0kuy2rq7OoBSzw==,IKbeIqNpxkaSNzpRcuEPSA=="
  private val (cinemarsh, marshAsked)    = read(marsh, "CinemarshTheMarshAcademy")
  private val (gateway, gatewayAsked)    = read(gatewayToken, "GatewayCinemaRossOnWye")
  private val (zeffirellis, zeffAsked)   = read(zeffirellisTokens, "ZeffirellisCinemaAmbleside")

  "a Veezi venue" should "be read as one sessions page a site, never a request for a day" in {
    marshAsked shouldBe Seq(s"$origin/sessions/?siteToken=$marsh")
    gatewayAsked shouldBe Seq(s"$origin/sessions/?siteToken=$gatewayToken")
    zeffAsked shouldBe Seq(
      s"$origin/sessions/?siteToken=tmXGcJSozkuxxsrBX8TcaA%3D%3D", s"$origin/sessions/?siteToken=%2BdYYSiUw0kuy2rq7OoBSzw%3D%3D",
      s"$origin/sessions/?siteToken=IKbeIqNpxkaSNzpRcuEPSA%3D%3D")
  }

  it should "give each film once with every session its page lists, the next one first" in {
    cinemarsh.map(_.movie.title) shouldBe Seq("Ebenezer", "Disney's Hexed")
    val ebenezer = cinemarsh.head
    ebenezer.showtimes should have size 6
    ebenezer.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 15, 0)
    ebenezer.showtimes.head.bookingUrl.value shouldBe s"$origin/purchase/5288?siteToken=$marsh"
    ebenezer.showtimes.map(_.bookingUrl.value).distinct should have size 6
    cinemarsh.last.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 11, 16, 15)
  }

  it should "carry the facts the page states: certificate, synopsis and poster" in {
    val ebenezer = cinemarsh.head
    ebenezer.ageRating.value shouldBe "12A"
    ebenezer.synopsis.value should startWith("This November, Johnny Depp is Ebenezer Scrooge.")
    ebenezer.synopsis.value should endWith("with Tramell Tillman and Ian McKellen.")
    ebenezer.posterUrl.value shouldBe s"$origin/Media/Poster?siteToken=$marsh&code=0000001025"
    ebenezer.movie.releaseYear shouldBe None
    gateway.find(_.movie.title == "Elf").value.ageRating.value shouldBe "PG"
  }

  it should "read the day without its year to the right year, a March run in 2027" in {
    val groundShows = zeffirellis.find(_.movie.title == "High Ground").value.showtimes.map(_.dateTime)
    groundShows shouldBe Seq(LocalDateTime.of(2027, 3, 14, 18, 0), LocalDateTime.of(2027, 3, 16, 18, 0), LocalDateTime.of(2027, 3, 18, 18, 0))
  }

  it should "keep a sold-out session, which has no link, and say nothing of a poster that is Veezi's placeholder" in {
    val nutcracker = gateway.find(_.movie.title.endsWith("The Nutcracker")).value
    nutcracker.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 14, 0))
    nutcracker.showtimes.head.bookingUrl shouldBe None
    nutcracker.showtimes.head.format shouldBe Nil
    zeffirellis.find(_.movie.title == "High Ground").value.posterUrl shouldBe None
  }

  it should "tag a subtitled session with its format" in {
    val hardOfHearing = zeffirellis.find(_.movie.title.startsWith("HARD OF HEARING")).value
    hardOfHearing.showtimes.map(_.format) shouldBe Seq(List("Subtitled"))
    zeffirellis.find(_.movie.title == "A Talent for Murder").value.showtimes.flatMap(_.format) shouldBe empty
  }

  "a venue of several Veezi sites" should "list the films of all of them, each session in the room of its site" in {
    zeffirellis.map(_.movie.title).toSet should contain allOf ("Ebenezer", "Elf", "A Talent for Murder", "La Traviata on Sydney Harbour", "The Cat in the Hat", "You Can See Everything")
    zeffirellis.find(_.movie.title == "Ebenezer").value.showtimes.flatMap(_.room).toSet shouldBe Set("Zeffirellis Main")
    zeffirellis.find(_.movie.title == "The Cat in the Hat").value.showtimes.flatMap(_.room).toSet shouldBe Set("Zeffs by the Park")
    zeffirellis.find(_.movie.title == "A Talent for Murder").value.showtimes.flatMap(_.room).toSet shouldBe Set("Fellinis")
    cinemarsh.flatMap(_.showtimes).flatMap(_.room) shouldBe empty
  }

  it should "list a film shown on two sites once, with the sessions of both in time order" in {
    val merged = VeeziSessionsClient.merged(cinemarsh ++ zeffirellis).filter(_.movie.title == "Ebenezer")
    merged should have size 1
    merged.head.showtimes should have size (6 + 13)
    merged.head.showtimes.map(_.dateTime) shouldBe merged.head.showtimes.map(_.dateTime).sorted
  }

  "a Veezi page" should "be asked for in English, whatever language the fetch prefers by default" in {
    // Veezi writes its days in the language the request prefers. The worker's fetch prefers Polish (`RealHttpFetch`), and the
    // Polish page (captured 2026-12-08, the by-film panel only) heads its days "niedziela 20, grudnia": read as it came, all
    // six Veezi venues went white from their first scrape (12-05 to 12-08).
    val polishByDefault = new FakeHttpFetch("veezi-sessions") {
      private val polish = new FakeHttpFetch("veezi-sessions-polish")
      override def get(url: String): String = polish.get(url)
      override def get(url: String, headers: Map[String, String]): String =
        if headers.get("Accept-Language").exists(_.startsWith("en")) then super.get(url) else polish.get(url)
    }
    val films = new VeeziSessionsClient(polishByDefault, origin, gatewayToken, UkRoster("GatewayCinemaRossOnWye"), () => at).fetch()
    films.map(_.movie.title) shouldBe gateway.map(_.movie.title)
    films.map(_.movie.title) should contain ("Elf")
  }
}
