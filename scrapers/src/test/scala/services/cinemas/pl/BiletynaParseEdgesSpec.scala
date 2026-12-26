package services.cinemas.pl

import ch.qos.logback.classic.Level
import clients.tools.{FakeHttpFetch, FixtureFile, ScriptedByUrlHttpFetch}
import models.{KinoLen, KinoUciechaCzluchow}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsArray, JsObject, Json}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.BiletynaWire.{FeedEvents, FeedPage, FeedRecord}
import tools.LogCapture

import java.util.concurrent.CopyOnWriteArrayList

/** Mutation-targeted edges of [[BiletynaClient]]: the recorded event-feed page and place pages with one value cut or
 *  edited -- a feed record's artwork and title, a place page's images, a feed page whose status, events or dates are
 *  wrong -- and what each failure says. */
class BiletynaParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val National = "test/resources/fixtures/biletyna-national/biletyna.pl"
  private val Desynced = "test/resources/fixtures/biletyna-filmweb-desynced/biletyna.pl"
  private val FeedJson = FixtureFile.read(s"$National/ajax/events.82b39c28")
  private val LenFeed  = FixtureFile.read(s"$Desynced/ajax/events.531d55ae")
  private val FullFeed = FixtureFile.read(s"$Desynced/ajax/events.c887c51c")
  private val LenUrl   = "https://biletyna.pl/Zyrardow/Kino-Len"
  private val LenPage  = BiletynaPlacePage(LenUrl)

  private val luna: FeedRecord = Json.parse(FeedJson).as[FeedPage].events.value match {
    case FeedEvents.Records(records) => records.head
    case FeedEvents.Unexpected(shown) => fail(s"unexpected events: $shown")
  }

  private def movies(record: FeedRecord) = BiletynaClient.parseFeed(KinoLen, Seq(record))

  "A feed record" should "give its film the artwork it names as a poster, and none for artwork 0 or less" in {
    movies(luna).flatMap(_.posterUrl) shouldBe Seq("https://biletyna.pl/file/get/id/396105")
    movies(luna.copy(artwork = Some(0L))).flatMap(_.posterUrl) shouldBe Nil
    movies(luna.copy(artwork = Some(-5L))).flatMap(_.posterUrl) shouldBe Nil
  }

  it should "keep a title that merely names a director whole, and read the descriptive form only when a segment follows" in {
    val bare = movies(luna.copy(artistName = Some("reżyseria: Jan Kowalski"))).head
    bare.movie.title shouldBe "reżyseria: Jan Kowalski"
    bare.movie.rawTitle shouldBe None
    bare.director shouldBe Nil
    val described = movies(luna.copy(artistName = Some("„Dyrygent\" | reżyseria: Ondřej Provazník | Czechy 2025"))).head
    described.movie.title shouldBe "Dyrygent"
    described.director shouldBe Seq("Ondřej Provazník")
  }

  "A place page" should "give its films the images its events carry, and none for an empty image" in {
    val html   = FixtureFile.read(s"$National/Czluchow/Kino-Uciecha")
    val images = """"image":"[^"]*"""".r
    BiletynaClient.parse(html, KinoUciechaCzluchow).flatMap(_.posterUrl) should not be empty
    images.findFirstIn(html) should not be empty
    BiletynaClient.parse(images.replaceAllIn(html, """"image":"""""), KinoUciechaCzluchow).flatMap(_.posterUrl) shouldBe Nil
  }

  // ── what a failed feed page says ────────────────────────────────────────────────────────────────────────────────

  "An event feed page" should "name the source and the head of the reply when it answers status false" in {
    val json = FeedJson.replace("\"status\":true", "\"status\":false")
    json should not be FeedJson
    the[IllegalStateException] thrownBy BiletynaClient.feedRecords("src", json) should
      have message s"src: event feed answered status false: ${json.take(200)}"
  }

  it should "name the source and the head of the reply when it carries no events, and the value when events are neither object nor array" in {
    val json = FeedJson.replace("\"events\":", "\"event\":")
    the[IllegalStateException] thrownBy BiletynaClient.feedRecords("src", json) should
      have message s"src: event feed carries no events: ${json.take(200)}"
    the[IllegalStateException] thrownBy BiletynaClient.feedRecords("src", """{"events":"x"}""") should
      have message "src: event feed's events is neither an object nor an array: \"x\""
  }

  private def lenHtml = new FakeHttpFetch("biletyna-filmweb-desynced").get(LenUrl)

  it should "fail, naming the venue, when none of a page's records parse, and read a short page whole" in {
    def remaining(feed: String) = BiletynaClient.remainingEvents(new ScriptedByUrlHttpFetch(_ => feed), LenPage, lenHtml)
    remaining(LenFeed) should not be empty
    val unreadable = LenFeed.replace("\"event_date\"", "\"event_dat\"")
    the[IllegalStateException] thrownBy remaining(unreadable) should
      have message s"$LenUrl: none of the 58 records on event-feed page 1 parse"
  }

  it should "give up, naming the venue's hall, once the feed has not ended after 20 pages" in {
    val asked = new CopyOnWriteArrayList[String]()
    val http  = new ScriptedByUrlHttpFetch(url => { asked.add(url); FullFeed })
    val failure = intercept[IllegalStateException](BiletynaClient.remainingEvents(http, LenPage, lenHtml))
    failure.getMessage should startWith(s"$LenUrl: event feed for hall 5126 did not end after 20 pages")
    asked.size shouldBe 20
  }

  it should "page on past a feed page of more than 100 records, and ask a hall's feed for a place page of more than 50 events" in {
    val feedPage = Json.parse(FullFeed).as[JsObject]
    val events   = (feedPage \ "events").as[JsObject]
    val extra    = events.value.values.head
    val over     = feedPage + ("events" -> (events + ("999999999" -> extra)))
    val asked    = new CopyOnWriteArrayList[String]()
    val http = new ScriptedByUrlHttpFetch(url => { asked.add(url); if (url.endsWith("page=1")) Json.stringify(over) else LenFeed })
    BiletynaClient.remainingEvents(http, LenPage, lenHtml).size should be > 101
    asked.size shouldBe 2

    val node   = org.jsoup.Jsoup.parse(lenHtml).select("script[type=application/ld+json]").first.data
    val place  = Json.parse(node).as[JsObject]
    val listed = (place \ "events").as[JsArray]
    val padded = place + ("events" -> (listed :+ listed.value.head))
    BiletynaClient.remainingEvents(new ScriptedByUrlHttpFetch(_ => LenFeed), LenPage, lenHtml.replace(node, Json.stringify(padded))) should not be empty
  }

  it should "name the venue when a full place page names no hall" in {
    val page = lenHtml.replaceAll("""get_filter\s*=\s*\{.*?\};""", "")
    the[IllegalStateException] thrownBy BiletynaClient.remainingEvents(new ScriptedByUrlHttpFetch(_ => FullFeed), LenPage, page) should
      have message s"$LenUrl lists 50 events but names no hall to page the rest from"
  }

  // ── the national feed ───────────────────────────────────────────────────────────────────────────────────────────

  "The national feed" should "say which venue it fell back to the place page for, and why" in {
    val http    = new FakeHttpFetch("biletyna-national")
    val page    = BiletynaPlacePage("https://biletyna.pl/Czluchow/Kino-Uciecha")
    val failing = new BiletynaNationalFeed(new ScriptedByUrlHttpFetch(_ => throw new java.io.IOException("feed down")), Set(page), (load: Runnable) => load.run())
    val log = LogCapture.capture(classOf[BiletynaClient].getName, Some(Level.WARN)) {
      new BiletynaClient(http, page, KinoUciechaCzluchow, nationalFeed = Some(failing)).fetch() should not be empty
    }
    log.map(_.getFormattedMessage).exists(_.startsWith(s"biletyna national feed unreadable, reading ${page.url} instead:")) shouldBe true
  }
}
