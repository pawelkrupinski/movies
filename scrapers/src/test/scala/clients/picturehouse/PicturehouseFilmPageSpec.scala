package clients.picturehouse

import java.time.{Instant, LocalDate}

import clients.tools.{FixtureFile, ScriptedByUrlHttpFetch}
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{DetailFetchOutcome, FilmDetail}
import services.cinemas.uk.{PicturehouseCinemaId, PicturehouseClient, PicturehouseFilmPage, PicturehouseParser, PicturehouseSchedule}

/**
 * Replays REAL Picturehouse film pages (`/movie-details/001/<film id>/film`, 2026-12-04; the head and the page's
 * synopsis-and-facts section kept, the rest of the 370 KB page removed, nothing else altered) through
 * [[PicturehouseFilmPage]] and the client's deferred detail. NEVER hits the network.
 */
class PicturehouseFilmPageSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def page(name: String): String = FixtureFile.read(s"test/resources/fixtures/picturehouse/www.picturehouses.com/movie-details/$name.html")

  "A Picturehouse film page" should "state the film's synopsis, every director, the cast and the certificate" in {
    val detail = PicturehouseFilmPage.parse(page("all-the-presidents-men"))
    detail.synopsis.value should startWith("In the run-up to the 1972 elections")
    detail.director shouldBe Seq("Alan J. Pakula")
    detail.cast shouldBe Seq("Robert Redford", "Dustin Hoffman", "Jason Robards", "Hal Holbrook", "Meredith Baxter")
    detail.ageRating.value shouldBe "15"
  }

  it should "list every director of a film with several" in {
    PicturehouseFilmPage.parse(page("george-michael-the-faith-tour")).director shouldBe Seq("David Austin", "Andrew Morahan")
  }

  it should "read the synopsis as text, its markup and entities gone" in {
    val synopsis = PicturehouseFilmPage.parse(page("dune-part-two-re-release")).synopsis.value
    synopsis should startWith("Arrakis is preparing for war.")
    synopsis should include("Paul Atreides (Timothée Chalamet)")
    synopsis should not include "<"
    synopsis should not include "&nbsp;"
  }

  it should "state no year: its Release Date is this booking's UK release (a 1976 film, 16 Nov 2025), never the film's" in {
    val detail = PicturehouseFilmPage.parse(page("all-the-presidents-men"))
    detail.releaseYear shouldBe None
    detail.runtimeMinutes shouldBe None
  }

  it should "read a page with nothing on it as an empty detail, not a failure" in {
    PicturehouseFilmPage.parse("<html><body></body></html>") shouldBe FilmDetail()
  }

  private val schedule = PicturehouseParser.parse(FixtureFile.read("test/resources/fixtures/picturehouse/www.picturehouses.com/api/scheduled-movies-ajax.json"))

  "A Picturehouse venue" should "name one film page per film for every cinema, and read it through the detail fetch" in {
    val today = LocalDate.of(2026, 12, 3)
    val faith = PicturehouseParser.moviesAt(schedule, PicturehouseCinemaId("003"), UkRoster("LittleTheatrePicturehouse"), today).find(_.movie.title.startsWith("George Michael")).value
    faith.filmUrl.value shouldBe "https://www.picturehouses.com/movie-details/001/HO00018750/film"
    val pages  = new ScriptedByUrlHttpFetch(u => if u == faith.filmUrl.value then page("george-michael-the-faith-tour") else throw new java.io.IOException(u))
    val client = new PicturehouseClient(new PicturehouseSchedule(new ScriptedByUrlHttpFetch(u => throw new java.io.IOException(s"schedule fetch asked for $u"))),
      PicturehouseCinemaId("003"), UkRoster("LittleTheatrePicturehouse"), () => Instant.parse("2026-12-03T10:00:00Z"), pages)
    client.fetchDetail(faith.filmUrl.value) match {
      case DetailFetchOutcome.Fetched(detail) => detail.cast shouldBe Seq("George Michael")
      case other                              => fail(s"expected the page, got $other")
    }
  }

  it should "share one detail group with every Picturehouse cinema, the page being the same at each" in {
    def client(id: String, cinema: String) = new PicturehouseClient(new PicturehouseSchedule(new ScriptedByUrlHttpFetch(_ => "")), PicturehouseCinemaId(id), UkRoster(cinema), () => Instant.EPOCH, new ScriptedByUrlHttpFetch(_ => ""))
    client("003", "LittleTheatrePicturehouse").detailGroup shouldBe client("005", "TheCameoPicturehouse").detailGroup
    client("003", "LittleTheatrePicturehouse").pagesSharedAcrossVenues shouldBe true
  }
}
