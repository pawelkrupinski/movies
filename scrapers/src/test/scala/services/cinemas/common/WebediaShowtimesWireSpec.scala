package services.cinemas.common

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Webedia showtimes wire DTOs: the recorded pages decode, an absent or oddly typed field still decodes. */
class WebediaShowtimesWireSpec extends AnyFlatSpec with Matchers {

  private val Pages = Seq(
    "webedia-de/www.filmstarts.de/_/showtimes/theater-A0263/d-2026-07-11/p-1.json" -> WebediaMarket.Germany,
    "webedia-es/www.sensacine.com/_/showtimes/theater-E0382/d-2026-09-05/p-1.json" -> WebediaMarket.Spain,
    "webedia-es/www.sensacine.com/_/showtimes/theater-E0291/d-2026-09-02/p-1.json" -> WebediaMarket.Spain,
  ).map((path, market) => (FixtureFile.read(s"test/resources/fixtures/$path"), market))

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
}
