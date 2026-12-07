package clients.jacrosite

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.GwynHallClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of Gwyn Hall, Neath (`gwynhall.com`, 2026-12-05): the Bigwave events plugin's list of its film
 * and event-cinema events from that day on (untouched), and the post-meta and trailer of two event pages (Hexed, The Graduate;
 * the rest of each page removed). NEVER hits the network.
 */
class GwynHallClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-05T09:00:00Z")
  private val site  = "https://gwynhall.com"

  private val asked = new ConcurrentLinkedQueue[String]
  private val http = new FakeHttpFetch("gwyn-hall") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val client = new GwynHallClient(http, site, UkRoster("GwynHallNeath"), () => at)
  private val films: Seq[CinemaMovie] = client.fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Gwyn Hall" should "be one request for the whole programme, never one for a film or a day" in {
    asked.asScala.toSeq shouldBe Seq(s"$site/wp-json/bigwave-events/v1/events?what=cinema,event-cinema&date_from=2026-12-05&limit=-1")
  }

  it should "give every screening of a film, in its room, deduplicated against the event's own date" in {
    val hexed = film("Hexed")
    hexed.showtimes should have size 10
    hexed.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 11, 0)
    hexed.showtimes.head.room shouldBe Some("Pod")
    hexed.showtimes.map(_.room.value).toSet shouldBe Set("Pod", "Studio", "Theatre")
    hexed.showtimes.map(_.dateTime).distinct should have size hexed.showtimes.size
  }

  it should "reach event cinema months ahead, each with the venue's booking link" in {
    val opera = film("RBO: Götterdämmerung (Opera)")
    opera.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 2, 3, 16, 45))
    opera.showtimes.head.bookingUrl.value should startWith("https://booking.gwynhall.com/sales/GWYNEA/book?perfcode=")
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max.getYear shouldBe 2027
  }

  it should "book a screening that has no link of its own from the event's page, which lists it" in {
    film("Hexed").showtimes.head.bookingUrl.value shouldBe s"$site/events/hexed/"
  }

  it should "carry the listing's synopsis, poster, page and the running slot as the runtime" in {
    val hexed = film("Hexed")
    hexed.synopsis.value should endWith("could change the world of witches forever.")
    hexed.posterUrl.value should startWith(s"$site/wp-content/uploads/2026/11/V34Ww_")
    hexed.filmUrl.value shouldBe s"$site/events/hexed/"
    hexed.movie.runtimeMinutes shouldBe Some(103)   // 11:00 to 12:43
  }

  it should "fold a subtitled showing into its film, flagged" in {
    val focker = film("Focker-in-Law")
    films.map(_.movie.title) should not contain "Focker-in-Law (SUBTITLED)"
    val subtitled = focker.showtimes.filter(_.format.contains("Subtitled"))
    subtitled.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 7, 19, 30))
    focker.showtimes.filterNot(_.format.contains("Subtitled")) should not be empty
  }

  it should "state the age rating, cast, director and trailer on the event's page, read afterwards" in {
    asked.clear()
    val hexed = client.fetchFilmDetail(s"$site/events/hexed/").value
    asked.asScala.toSeq shouldBe Seq(s"$site/events/hexed/")
    hexed.ageRating.value shouldBe "PG"
    hexed.cast shouldBe Seq("Hailee Steinfeld", "Rashida Jones", "Jodie Foster")
    hexed.director shouldBe Seq("Jason Hand", "Fawn Veerasunthorn")
    hexed.trailerUrl.value shouldBe "https://www.youtube.com/embed/IuosV-TRxDU"
    client.fetchFilmDetail(s"$site/events/the-graduate/").value.director shouldBe Seq("Mike Nichols")
  }

  it should "give no detail for a page off its own site" in {
    client.fetchFilmDetail("https://flicks.co.uk/movie/hexed/").value shouldBe services.cinemas.common.FilmDetail()
  }
}
