package clients.admitone

import java.time.Instant

import clients.tools.{FixtureFile, ScriptedByUrlHttpFetch}
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{DetailFetchOutcome, FilmDetail}
import services.cinemas.uk.{AdmitOneClient, AdmitOneEventPage, AdmitOneLayout}

/**
 * Replays REAL Admit One event pages (2026-12-04: Arc Rotherham `/event/104079`, Movie House Coleraine
 * `/coleraine/event/506/…`, Genesis `/event/114404`; the film's block kept, the page's navigation and showtimes removed,
 * nothing else altered) through [[AdmitOneEventPage]] and the client's deferred detail. NEVER hits the network.
 */
class AdmitOneEventPageSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def page(name: String): String = FixtureFile.read(s"test/resources/fixtures/admitone-events/$name.html")

  private val arc       = AdmitOneEventPage.parse(page("arc-rotherham-muppets-christmas-carol"))
  private val moviehouse = AdmitOneEventPage.parse(page("moviehouse-coleraine-santa-claus-the-movie"))
  private val genesis   = AdmitOneEventPage.parse(page("genesis-its-a-wonderful-life-80th-anniversary"))

  "An Admit One event page" should "state only a running time and a synopsis where the venue fills in nothing else (Arc)" in {
    arc.runtimeMinutes.value shouldBe 105
    arc.synopsis.value should startWith("Christmas Classics are back at The Arc Cinema")
    arc.director shouldBe empty
    arc.cast shouldBe empty
    arc.genres shouldBe empty
  }

  it should "add genre and cast where the venue fills them in (Movie House)" in {
    moviehouse.runtimeMinutes.value shouldBe 107
    moviehouse.genres shouldBe Seq("Family")
    moviehouse.cast shouldBe Seq("Dudley Moore", "John Lithgow", "David Huddleston")
    moviehouse.synopsis.value should startWith("The first half of this film")
  }

  it should "add the director too where the venue fills it in (Genesis)" in {
    genesis.director shouldBe Seq("Frank Capra")
    genesis.cast.take(2) shouldBe Seq("James Stewart", "Donna Reed")
    genesis.genres shouldBe Seq("Family", "Romance", "Drama", "Fantasy")
    genesis.runtimeMinutes.value shouldBe 130
    genesis.synopsis.value should startWith("Celebrating 80 Years of Christmas Magic")
  }

  it should "state no year: Genesis's Release Date (11/12/2026) is the booking's, for a 1946 film" in {
    genesis.releaseYear shouldBe None
  }

  it should "read a page with nothing on it as an empty detail, not a failure" in {
    AdmitOneEventPage.parse("<html><body></body></html>") shouldBe FilmDetail()
  }

  private def client(layout: AdmitOneLayout, pages: ScriptedByUrlHttpFetch) =
    new AdmitOneClient(pages, "https://www.genesiscinema.co.uk/whatson/all", layout, UkRoster("GenesisTowerHamlets"), () => Instant.EPOCH)

  "An Admit One venue" should "read a film's event page through the detail fetch" in {
    val url    = "https://www.genesiscinema.co.uk/event/114404"
    val pages  = new ScriptedByUrlHttpFetch(u => if u == url then page("genesis-its-a-wonderful-life-80th-anniversary") else throw new java.io.IOException(u))
    client(AdmitOneLayout.AllFilms, pages).fetchDetail(url) match {
      case DetailFetchOutcome.Fetched(detail) => detail.director shouldBe Seq("Frank Capra")
      case other                              => fail(s"expected the page, got $other")
    }
  }

  it should "ask for no page where its layout has none (Merlin's, the Mallard's)" in {
    val pages = new ScriptedByUrlHttpFetch(u => throw new java.io.IOException(s"asked for $u"))
    client(AdmitOneLayout.FullSchedule, pages).fetchDetail("https://x/") shouldBe DetailFetchOutcome.Fetched(FilmDetail())
  }

  it should "ask for no page off its own site: the flicks.co.uk link a listing kept from the retired source" in {
    val pages = new ScriptedByUrlHttpFetch(u => throw new java.io.IOException(s"asked for $u"))
    client(AdmitOneLayout.AllFilms, pages).fetchDetail("https://www.flicks.co.uk/movie/verity/") shouldBe DetailFetchOutcome.Fetched(FilmDetail())
  }

  it should "keep its own detail group" in {
    val none = new ScriptedByUrlHttpFetch(_ => "")
    client(AdmitOneLayout.AllFilms, none).detailGroup should not be new AdmitOneClient(none, "https://x/", AdmitOneLayout.Panels, UkRoster("ArcCinemaRotherham"), () => Instant.EPOCH).detailGroup
  }
}
