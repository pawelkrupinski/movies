package clients.haslemere

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.MonadBoxOfficeClient

import scala.jdk.CollectionConverters.*

/**
 * Haslemere Hall's cinema, moved off the retired flicks.co.uk onto its own Monad box office, replayed from REAL captures (2026-12-07):
 * the Cinema genre's page, its list answer and the six film pages (two with one screening, four with several), with their styles and
 * scripts removed. NEVER hits the network.
 */
class HaslemereHallSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://www.haslemerehall.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("haslemere-hall") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
    override def post(url: String, body: String, contentType: String): String = { asked.add(s"POST $url $body"); super.post(url, body, contentType) }
  }
  private val cinema = UkRoster("HaslemereHallCinema")
  private def client(now: String) = new MonadBoxOfficeClient(http, base, "/sales/genres/cinema", cinema, () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Haslemere Hall box office" should "be the category page, one list call and one page a film, never a request a day" in {
    asked.asScala.toSeq.sorted shouldBe Seq(
      s"$base/sales/genres/cinema",
      s"$base/sales/genres/cinema/a-talent-for-murder-15",
      s"$base/sales/genres/cinema/ebenezer-12a",
      s"$base/sales/genres/cinema/ghosts---the-possession-of-but",
      s"$base/sales/genres/cinema/merry-christmas-aubrey-flint-p",
      s"$base/sales/genres/cinema/prima-facie-15",
      s"$base/sales/genres/cinema/the-cat-in-the-hat-pg",
      s"""POST $base/sales/Ajax/Ajax.svc/FolderGetChildrenPaged {"folderId":"68c9ee20-b79b-e311-9423-0a2360699ae7","folderAndProductFilter":null,"page":1,"pageSize":100}""").sorted
  }

  it should "give the six films listed, each with its certificate off the title" in {
    films.map(_.movie.title).sorted shouldBe Seq("A TALENT FOR MURDER", "EBENEZER", "GHOSTS - THE POSSESSION OF BUTTON HALL", "MERRY CHRISTMAS AUBREY FLINT", "PRIMA FACIE", "THE CAT IN THE HAT")
  }

  it should "read the one screening a film page prints in its own folder, with its booking page" in {
    val ghosts = film("GHOSTS - THE POSSESSION OF BUTTON HALL")
    ghosts.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 9, 19, 30))
    ghosts.showtimes.head.bookingUrl.value shouldBe s"$base/sales/genres/cinema/ghosts---the-possession-of-but"
    film("PRIMA FACIE").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 14, 19, 30))
  }

  it should "read every screening of a film that has several, each with its own booking page" in {
    val ebenezer = film("EBENEZER")
    ebenezer.showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 22, 14, 30), LocalDateTime.of(2026, 12, 22, 19, 30), LocalDateTime.of(2026, 12, 23, 14, 30), LocalDateTime.of(2026, 12, 23, 19, 30))
    ebenezer.showtimes.head.bookingUrl.value shouldBe s"$base/sales/genres/cinema/ebenezer-12a/tuesday-22nd-december--230pm"
    film("THE CAT IN THE HAT").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 29, 14, 30), LocalDateTime.of(2026, 12, 30, 14, 30))
  }

  it should "take the certificate the venue prints after a title as the age rating and leave it off the title" in {
    film("GHOSTS - THE POSSESSION OF BUTTON HALL").ageRating shouldBe Some("PG")
    film("PRIMA FACIE").ageRating shouldBe Some("15")
    films.map(_.movie.rawTitle).distinct shouldBe Seq(None)
  }

  it should "give the synopsis, poster, trailer and film page, and no year, running time, cast or genre it does not offer" in {
    val ghosts = film("GHOSTS - THE POSSESSION OF BUTTON HALL")
    ghosts.synopsis.value should startWith ("You can now see a feature film of your favourite BBC comedy tv series Ghosts")
    ghosts.posterUrl.value shouldBe s"$base/sales/Images/Image.ashx?ImageId=d59224e4-8ade-f111-ba5c-0210bc7314a7"
    ghosts.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=tXTjMR-zac0"
    ghosts.filmUrl.value shouldBe s"$base/sales/genres/cinema/ghosts---the-possession-of-but"
    films.map(f => (f.movie.releaseYear, f.movie.releaseYearUpperBound, f.movie.runtimeMinutes, f.cast, f.movie.genres)).distinct shouldBe Seq((None, None, None, Nil, Nil))
  }

  it should "leave out the screenings before the day it is asked on and the films left with none" in {
    val later = client("2026-12-18T10:00:00Z").fetch()
    later.map(_.movie.title).sorted shouldBe Seq("A TALENT FOR MURDER", "EBENEZER", "MERRY CHRISTMAS AUBREY FLINT", "THE CAT IN THE HAT")
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 18)
  }
}
