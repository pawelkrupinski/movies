package clients.leigh

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.LeighFilmFactoryClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of Leigh Film Factory's own site (2026-12-04): the box office's two pages trimmed to five of
 * their 18 films, one of them sold out with no day on sale, and the pages of four of them, scripts, styles and comments removed. NEVER hits the network.
 */
class LeighFilmFactoryClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.leighfilmfactory.com"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("leigh") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new LeighFilmFactoryClient(http, origin, UkRoster("LeighFilmFactory"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Leigh Film Factory" should "ask each box office page once and each film's page once, never a day" in {
    asked.asScala.toSeq.take(2) shouldBe Seq(s"$origin/bo.php?cat=all", s"$origin/bo.php?page=2")
    asked.asScala.toSet should have size 6
    asked should have size 6
  }

  it should "list every day on sale of each film with its TicketSource booking link" in {
    films.map(_.movie.title) should contain allOf ("Think of England", "Santiago: The Camino Therapy", "The Choral", "The Rocky Horror Picture Show")
    film("Think of England").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 6, 14, 0), LocalDateTime.of(2026, 12, 11, 19, 30))
    film("Think of England").showtimes.flatMap(_.bookingUrl) shouldBe Seq("https://www.ticketsource.co.uk/leigh-film-factory/t-rzjvkqz", "https://www.ticketsource.co.uk/leigh-film-factory/t-ldxpldp")
  }

  it should "leave out a sold-out film that names no day on sale" in {
    films.map(_.movie.title) should not contain "The Puppet Folk Experience followed by"
  }

  it should "carry the credits, genres, running time, year, certificate, synopsis, poster and trailer a film's page offers" in {
    val choral = film("The Choral")
    choral.director shouldBe Seq("Nicholas Hytner")
    choral.cast shouldBe Seq("Taylor Uttley", "Oliver Briscombe", "Amara Okereke")
    choral.movie.genres shouldBe Seq("Drama", "History", "Music")
    choral.movie.runtimeMinutes shouldBe Some(113)
    choral.movie.releaseYear shouldBe Some(2025)
    choral.ageRating shouldBe Some("12A")
    choral.synopsis.value should startWith ("A choral society's male members enlist in World War I")
    choral.trailerUrl.value shouldBe "https://www.youtube.com/embed/2YL4_bEKSzc"
    choral.posterUrl.value shouldBe s"$origin/img/p_choral.jpg"
    choral.filmUrl.value shouldBe s"$origin/film.php?id=569"
  }
}
