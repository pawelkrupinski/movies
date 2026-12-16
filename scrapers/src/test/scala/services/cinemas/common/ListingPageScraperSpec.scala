package services.cinemas.common

import models.{Cinema, CinemaMovie, KinoMuranow, Movie}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import clients.tools.ScriptedByUrlHttpFetch
import tools.HttpFetch
import scala.jdk.CollectionConverters.*
import services.cinemas.UnreadLedger.unreadLedger

class ListingPageScraperSpec extends AnyFlatSpec with Matchers {

  private val PageUrl   = "https://kino.example.pl/repertuar/"
  private val PublicUrl = "https://kino.example.pl"

  /** Answers the one page with its URL as the body, so the parse can show what it was given. */
  private final class PageFetch(read: java.util.concurrent.ConcurrentLinkedQueue[String] = new java.util.concurrent.ConcurrentLinkedQueue[String])
      extends ScriptedByUrlHttpFetch(url => { read.add(url); s"<html>$url</html>" }) {
    def reads: List[String] = read.asScala.toList
  }

  private class OnePageClient(http: HttpFetch) extends ListingPageScraper(http, PageUrl, PublicUrl) {
    val cinema: Cinema = KinoMuranow
    protected def parsePage(html: String): Seq[CinemaMovie] =
      Seq(CinemaMovie(Movie(html), cinema, None, None, None, Nil, Nil, Nil))
  }

  "A ListingPageScraper" should "read its one page on each scrape and parse that body" in {
    val http   = new PageFetch
    val client = new OnePageClient(http)
    client.fetch().map(_.movie.title) shouldBe Seq(s"<html>$PageUrl</html>")
    client.fetch()
    http.reads shouldBe List(PageUrl, PageUrl)
  }

  it should "scrape the page's host and link the venue's public page" in {
    val client = new OnePageClient(new PageFetch)
    client.scrapeHosts shouldBe CinemaScraper.hostsOf(PageUrl)
    client.sourceUrl shouldBe Some(PublicUrl)
  }

  it should "fail the scrape when the page cannot be read, rather than list nothing" in {
    val failing = new ScriptedByUrlHttpFetch(url => throw new java.io.IOException(s"down: $url"))
    an[Exception] should be thrownBy new OnePageClient(failing).fetch()
  }
}
