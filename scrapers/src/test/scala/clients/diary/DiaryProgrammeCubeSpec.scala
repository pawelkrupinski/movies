package clients.diary

import java.time.{Instant, LocalDateTime}

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.DiaryProgrammeClient

/**
 * The same software on the Cube Microplex's site (Bristol, captured 2026-12-04): the film view trimmed to five of its 15 events
 * and their pages. Its credits lines name the director ("Dir: Ted Kotcheff"), the language and the certificate ("Cert :18 (CTBA)")
 * in other orders than Star and Shadow's.
 */
class DiaryProgrammeCubeSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.cubecinema.com"
  private val http   = new FakeHttpFetch("diary")
  private val films: Seq[CinemaMovie] = new DiaryProgrammeClient(http, origin, UkRoster("CubeCinemaBristol"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Cube" should "list the film events of its programme with every showing, a sold-out one included" in {
    films.map(_.movie.title).toSet shouldBe Set("Christmas in Connecticut", "You Can See Everything", "Wake in Fright", "Raise The Red Lantern", "BLUESCREEN")
    film("You Can See Everything").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 17, 0), LocalDateTime.of(2026, 12, 16, 19, 0))
    film("Christmas in Connecticut").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 18, 0))
  }

  it should "read the director, year, country, running time and certificate however the line orders them" in {
    val fright = film("Wake in Fright")
    fright.director shouldBe Seq("Ted Kotcheff")
    fright.movie.releaseYear shouldBe Some(1971)
    fright.movie.countries shouldBe Seq("Australia")
    fright.movie.runtimeMinutes shouldBe Some(109)
    fright.ageRating shouldBe Some("18")
    val connecticut = film("Christmas in Connecticut")
    connecticut.ageRating shouldBe Some("18")
    connecticut.director shouldBe Seq("Peter Godfrey")
    film("You Can See Everything").director shouldBe Seq("Nathan Fielder", "Lance Oppenheimer")
    film("Raise The Red Lantern").movie.countries shouldBe Seq("China")
  }

  it should "give an event with no credits line its title, showing and synopsis alone" in {
    val bluescreen = film("BLUESCREEN")
    bluescreen.movie.releaseYear shouldBe None
    bluescreen.ageRating shouldBe None
    bluescreen.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 27, 19, 30))
  }
}
