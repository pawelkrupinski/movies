package clients.jacrosite

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.{FakeHttpFetch, FixtureFile}
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{TaposProgrammeClient, TaposProgrammeParser}

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of Rex Cinema Elland (`www.rexelland.co.uk`, 2026-12-05: the three programme pages and the page of
 * each film that has screenings on sale; scripts, styles, comments, the head and the footer removed, nothing else altered) and
 * the home pages of its sister venues Roxy Ulverston and Picture House Keighley, on the same template. NEVER hits the network.
 */
class TaposProgrammeClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-05T09:00:00Z")
  private val site = "https://www.rexelland.co.uk"

  private val asked = new ConcurrentLinkedQueue[String]
  private val http = new FakeHttpFetch("tapos-programme") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new TaposProgrammeClient(http, site, UkRoster("RexElland"), () => at).fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "a Tapos programme venue" should "read its three programme pages and the page of each film with screenings on sale, once each" in {
    val requests = asked.asScala.toSeq.map(_.stripPrefix(site))
    requests.take(3) shouldBe Seq("/", "/coming-soon", "/event-cinema")
    requests.drop(3).foreach(_ should startWith("/film/"))
    requests.drop(3).distinct shouldBe requests.drop(3)
    requests.drop(3) should have size 9
    requests should not contain "/film/the-cat-in-the-hat"   // coming soon with an expected date and nothing on sale: no screening to read
  }

  it should "give every screening of a film, past the days its programme page prints" in {
    val hexed = film("Hexed")
    hexed.showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 5, 14, 30), LocalDateTime.of(2026, 12, 6, 13, 45), LocalDateTime.of(2026, 12, 7, 17, 20),
      LocalDateTime.of(2026, 12, 8, 17, 20), LocalDateTime.of(2026, 12, 9, 17, 20), LocalDateTime.of(2026, 12, 10, 17, 20))
    hexed.showtimes.head.bookingUrl.value shouldBe s"$site/book/2437"
  }

  it should "reach the coming-soon and event-cinema screenings months ahead, in the right year" in {
    film("National Theatre Live: Hay Fever").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 14, 19, 45))
    film("Arthur Christmas").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 19, 10, 30))   // "10:30 = Santa Special"
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max.getYear shouldBe 2027
  }

  it should "carry the facts a film's page states: synopsis, genre, runtime, director, cast, certificate, poster, trailer" in {
    val hexed = film("Hexed")
    hexed.synopsis.value should startWith("An impulsive and unconventional teenage girl named Billie")
    hexed.synopsis.value should endWith("could change the world of witches forever.")
    hexed.movie.genres shouldBe Seq("Animation")
    hexed.movie.runtimeMinutes shouldBe Some(103)
    hexed.director shouldBe Seq("Jason Hand", "Fawn Veerasunthorn")
    hexed.cast shouldBe Seq("Hailee Steinfeld", "Rashida Jones", "Jodie Foster")
    hexed.ageRating.value shouldBe "PG"
    hexed.posterUrl.value shouldBe "https://cdn.taposapp.com/poster/600x900/qMX74JFk6LnGa0kAIQsCwtuO7FEd0_fqX5LMbUd2gFk.jpg"
    hexed.trailerUrl.value should startWith("https://www.youtube-nocookie.com/embed/9ke5KSOUl-U")
    hexed.filmUrl.value shouldBe s"$site/film/hexed"
    hexed.movie.releaseYear shouldBe None
  }

  it should "split a genre the venue joins with a slash (Verity: Romance/Drama)" in {
    film("Verity").movie.genres shouldBe Seq("Romance", "Drama")
    film("Verity").ageRating.value shouldBe "15"
  }

  it should "tell each film once however many programme pages list it" in {
    films.map(_.movie.title).distinct should have size films.size
    films.flatMap(_.showtimes).flatMap(_.bookingUrl).distinct should have size films.flatMap(_.showtimes).size
  }

  "the sister venues' programme pages" should "read with the same template: Roxy Ulverston and Picture House Keighley" in {
    def cards(host: String) = TaposProgrammeParser.cards(FixtureFile.read(s"test/resources/fixtures/tapos-programme/$host/.html"), s"https://$host")
    val roxy = cards("roxyulverston.co.uk")
    roxy.map(_.title) should contain allOf ("Ebenezer", "Hexed", "Verity")
    roxy.foreach(_.url should startWith("https://roxyulverston.co.uk/film/"))
    roxy.forall(_.hasScreenings) shouldBe true
    cards("picturehousekeighley.co.uk") should not be empty
  }
}
