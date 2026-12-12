package clients.biletyna

import clients.tools.{FakeHttpFetch, FixtureFile, ScriptedByUrlHttpFetch}
import models.*
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{DetailFetchOutcome, FilmDetail}
import services.cinemas.pl.{BiletynaClient, BiletynaFilmPage, BiletynaFilmPages, BiletynaPlacePage}

/**
 * Replays REAL biletyna.pl film pages (`/film/<slug>`, captured 2026-12-12; the head's JSON-LD kept, the page's reviews and
 * its other-venue events list removed, nothing else altered) through [[BiletynaFilmPage]], and the client's deferred
 * detail. NEVER hits the network.
 */
class BiletynaFilmPageSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def page(slug: String): String = FixtureFile.read(s"test/resources/fixtures/biletyna-film-pages/biletyna.pl/film/$slug.html")

  "A biletyna film page" should "state the film's synopsis, poster and trailer" in {
    val detail = BiletynaFilmPage.parse(page("Backrooms-Bez-wyjscia"))
    detail.synopsis.value should startWith("W piwnicy salonu meblowego pojawia się przejście")
    detail.posterUrl.value shouldBe "https://biletyna.pl/file/get/id/366629"
    detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=J1r0ho-EgRs"
  }

  it should "read the synopsis as text, its entities decoded" in {
    val synopsis = BiletynaFilmPage.parse(page("Film-Perfect-Days-rez-Wim-Wenders")).synopsis.value
    synopsis should include("„Lisbon Story\" i „Nieba nad Berlinem\"")
    synopsis should not include "&quot;"
  }

  it should "state no trailer when the page names no video" in {
    BiletynaFilmPage.parse(page("Film-Perfect-Days-rez-Wim-Wenders")).trailerUrl shouldBe None
  }

  it should "state nothing a listing is identified by: no director, year, runtime or cast" in {
    val detail = BiletynaFilmPage.parse(page("Lalka-2026"))
    (detail.director, detail.releaseYear, detail.runtimeMinutes, detail.cast) shouldBe ((Nil, None, None, Nil))
  }

  it should "read a page with nothing on it as an empty detail, not a failure" in {
    BiletynaFilmPage.parse("<html><body></body></html>") shouldBe FilmDetail()
  }

  private val Lalka = "https://biletyna.pl/film/Lalka-2026"

  "A biletyna venue" should "name the film's one page, not the event's booking link, and read it through the detail fetch" in {
    val len       = new BiletynaClient(new FakeHttpFetch("biletyna-filmweb-desynced"), BiletynaPlacePage("https://biletyna.pl/Zyrardow/Kino-Len"), KinoLen).fetch()
    val lalka     = len.find(_.movie.title == "Lalka (2026)").value
    lalka.filmUrl.value shouldBe Lalka
    lalka.showtimes.flatMap(_.bookingUrl).forall(_.contains("?eid=")) shouldBe true
    val pages  = new ScriptedByUrlHttpFetch(u => if (u == Lalka) page("Lalka-2026") else throw new java.io.IOException(u))
    val client = new BiletynaClient(new FakeHttpFetch("biletyna-filmweb-desynced"), BiletynaPlacePage("https://biletyna.pl/Zyrardow/Kino-Len"), KinoLen, detailHttp = Some(pages))
    client.fetchDetail(lalka.filmUrl.value) match {
      case DetailFetchOutcome.Fetched(detail) => detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=UsmL7HKwVWM"
      case other                              => fail(s"expected the page, got $other")
    }
  }

  it should "share one detail group with every biletyna venue, and its page reader own every film page" in {
    val client = new BiletynaClient(new ScriptedByUrlHttpFetch(_ => ""), BiletynaPlacePage("https://biletyna.pl/Zyrardow/Kino-Len"), KinoLen)
    client.detailGroup shouldBe BiletynaFilmPages.DetailGroup
    client.pagesSharedAcrossVenues shouldBe true
    new BiletynaFilmPages(new ScriptedByUrlHttpFetch(_ => "")).sharesPage(Lalka) shouldBe true
  }
}
