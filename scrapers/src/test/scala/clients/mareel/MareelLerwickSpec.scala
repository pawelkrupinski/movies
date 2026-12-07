package clients.mareel

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{MonadBoxOfficeClient, MonadBoxOfficeParser}

import scala.jdk.CollectionConverters.*

/**
 * Mareel, Lerwick, moved off the retired flicks.co.uk onto Shetland Arts' own box office, replayed from REAL captures (2026-12-07): the
 * Film category's page, the Film folder's list answer (cut to the films captured here and three of the box office's other folders) and
 * five film pages (Ebenezer, Elf, The Cat in the Hat, La Bola Negra, Fjord) with their styles and scripts removed. NEVER hits the network.
 */
class MareelLerwickSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://tickets.shetlandarts.org"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("mareel-lerwick") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
    override def post(url: String, body: String, contentType: String): String = { asked.add(s"POST $url $body"); super.post(url, body, contentType) }
  }
  private val cinema = UkRoster("MareelLerwickShetlandIslands")
  private def client(now: String) = new MonadBoxOfficeClient(http, base, "/sales/categories/film", cinema, () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Mareel box office" should "be the category page, one list call and one page a film, never a request a day" in {
    asked.asScala.toSeq.sorted shouldBe Seq(
      s"$base/sales/categories/film",
      s"$base/sales/categories/film/ebenezer",
      s"$base/sales/categories/film/elf-2003",
      s"$base/sales/categories/film/fjord",
      s"$base/sales/categories/film/la-bola-negra",
      s"$base/sales/categories/film/the-cat-in-the-hat",
      s"""POST $base/sales/Ajax/Ajax.svc/FolderGetChildrenPaged {"folderId":"6ccd3fac-2539-e611-9465-02f76648f320","folderAndProductFilter":null,"page":1,"pageSize":100}""").sorted
  }

  it should "give the films only: the quiz, the Minis series, the workshops and the donation page are no film" in {
    films.map(_.movie.title).sorted shouldBe Seq("Ebenezer", "Elf", "Fjord", "La Bola Negra", "The Cat in the Hat")
  }

  it should "give every screening of a film with its screen and its own booking page" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes should have size 10
    ebenezer.showtimes.map(_.dateTime).head shouldBe LocalDateTime.of(2026, 12, 9, 15, 0)
    ebenezer.showtimes.map(_.dateTime).last shouldBe LocalDateTime.of(2026, 12, 23, 15, 15)
    ebenezer.showtimes.flatMap(_.room).distinct.sorted shouldBe Seq("Screen 1", "Screen 2")
    ebenezer.showtimes.head.bookingUrl.value shouldBe s"$base/sales/categories/film/ebenezer/300pm-wednesday-9-december-202"
    film("The Cat in the Hat").showtimes should have size 12
  }

  it should "give the certificate, synopsis, poster, trailer and film page" in {
    val ebenezer = film("Ebenezer")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.synopsis.value should startWith ("Johnny Depp leads an all-star cast in a bold reimagining")
    ebenezer.posterUrl.value shouldBe s"$base/sales/Images/Image.ashx?ImageId=37f99137-f4e8-f111-ba5c-0210bc7314a7"
    ebenezer.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=D-n-lqKVr78"
    ebenezer.filmUrl.value shouldBe s"$base/sales/categories/film/ebenezer"
    film("La Bola Negra").ageRating shouldBe Some("15")
    film("Fjord").trailerUrl.value shouldBe "https://www.youtube.com/watch?v=frg59VOungA"
  }

  it should "read a bracketed year after a title as the production year and keep the printed title as the raw one" in {
    val elf = film("Elf")
    elf.movie.releaseYear shouldBe Some(2003)
    elf.movie.rawTitle shouldBe Some("Elf (2003)")
    films.filterNot(_ eq elf).map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out the screenings before the day it is asked on and the films left with none" in {
    val later = client("2026-12-14T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 15)
    later.map(_.movie.title) should contain ("Elf")
    later.map(_.movie.title) should not contain "La Bola Negra"
  }

  it should "fail on a list that was paged, and on a page that embeds no folder" in {
    val paged = """{"d":{"Results":[],"Count":23,"Pages":1,"Page":0,"PageSize":100}}"""
    an[IllegalArgumentException] should be thrownBy MonadBoxOfficeParser.filmPaths("/sales/categories/film", paged)
    an[IllegalArgumentException] should be thrownBy MonadBoxOfficeParser.filmFolderId("<html>maintenance</html>")
    an[IllegalArgumentException] should be thrownBy MonadBoxOfficeParser.film("<html>maintenance</html>", base, base, cinema, LocalDate.of(2026, 12, 7))
  }
}
