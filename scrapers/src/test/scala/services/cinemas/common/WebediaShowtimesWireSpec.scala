package services.cinemas.common

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import tools.Equivalence

/** The Webedia showtimes wire DTOs: the recorded pages decode, an absent or oddly typed field still decodes, and the DTO reader
 *  reads exactly what the hand-lookup reader it replaced read, on every recorded page and one-value variant of each. */
class WebediaShowtimesWireSpec extends AnyFlatSpec with Matchers {

  private val Pages = Seq(
    "webedia-de/www.filmstarts.de/_/showtimes/theater-A0263/d-2026-07-11/p-1.json" -> WebediaMarket.Germany,
    "webedia-es/www.sensacine.com/_/showtimes/theater-E0382/d-2026-09-05/p-1.json" -> WebediaMarket.Spain,
    "webedia-es/www.sensacine.com/_/showtimes/theater-E0291/d-2026-09-02/p-1.json" -> WebediaMarket.Spain,
  ).map((path, market) => (FixtureFile.read(s"test/resources/fixtures/$path"), market))
  private val Keys = Seq("pagination", "totalPages", "results", "movie", "internalId", "title", "originalTitle", "data", "productionYear", "runtime",
    "genres", "translate", "countries", "localizedName", "name", "credits", "position", "person", "firstName", "lastName", "cast", "nodes", "rank",
    "actor", "poster", "url", "synopsisFull", "releases", "certificate", "code", "showtimes", "startsAt", "ticketing", "urls", "tags")

  "the DTOs" should "decode the recorded pages" in {
    Pages.foreach { (body, _) =>
      val page = WebediaShowtimesWire.page(body)
      page.results should not be empty
      page.results.flatMap(_.movie).flatMap(_.title) should not be empty
      page.results.flatMap(_.showtimes).flatMap(_._2).flatMap(_.startsAt) should not be empty
    }
  }

  it should "decode a page, a result and a film with every field absent" in {
    WebediaShowtimesWire.page("{}") shouldBe WebediaShowtimesWire.Page(None, Nil)
    WebediaShowtimesWire.page("""{"results":[{}]}""").results shouldBe Seq(WebediaShowtimesWire.Result(None, Nil))
    WebediaShowtimesWire.page("""{"results":[{"movie":{}}]}""").results.head.movie.get.internalId shouldBe None
  }

  it should "read a field of another type as absent" in {
    val page = WebediaShowtimesWire.page(
      """{"pagination":{"totalPages":"2"},"results":[{"movie":{"internalId":"7","title":3,"genres":{},"cast":{"nodes":[1,{"rank":"1"}]}},"showtimes":{"original":4,"dubbed":[{"startsAt":5,"data":{"ticketing":[1,{"urls":"u"}]}}]}}]}""")
    page.totalPages shouldBe None
    page.results.head.movie.get.title shouldBe None
    page.results.head.movie.get.genres shouldBe Nil
    page.results.head.showtimes.map(_._1) shouldBe Seq("original", "dubbed")
    page.results.head.showtimes.map(_._2.size) shouldBe Seq(0, 1)
  }

  "the DTO reader" should "read every variant of the recorded pages as the hand-lookup reader did" in {
    val variants = Pages.flatMap { (body, market) =>
      // the whole page once, the variants on its first five results (heap)
      val sample = Json.parse(body).as[JsObject] + ("results" -> JsArray((Json.parse(body) \ "results").as[Seq[JsValue]].take(5)))
      (market, body) +: WireVariants.variants(sample, Keys).map(variant => (market, variant.toString))
    } ++ Seq((WebediaMarket.Germany, "{}"), (WebediaMarket.Spain, "[]"), (WebediaMarket.Spain, """{"results":3}"""))
    val render = (parse: (String, WebediaMarket) => WebediaShowtimesPage.Page) => (in: (WebediaMarket, String)) =>
      scala.util.Try(parse(in._2, in._1)).fold(e => Seq(s"threw ${e.getClass.getSimpleName}"), page => Seq(page.totalPages.toString) ++ page.films.map(_.toString))
    val frozen = (json: String, market: WebediaMarket) => {
      val page = FrozenWebediaShowtimesPage.parsePage(json, market)
      WebediaShowtimesPage.Page(page.films.map(f => WebediaShowtimesPage.RawWebediaFilm(f.internalId, f.title, f.originalTitle, f.year,
        f.runtimeMinutes, f.genres, f.countries, f.director, f.cast, f.posterUrl, f.synopsis, f.ageRating, f.showtimes)), page.totalPages)
    }
    val verdict = Equivalence.assertEquivalent(variants, render(frozen), render(WebediaShowtimesPage.parsePage), minimum = 50, show = _._2.take(60))
    verdict.mismatched shouldBe 0
  }
}
