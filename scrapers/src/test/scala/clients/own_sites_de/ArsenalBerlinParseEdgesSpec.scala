package clients.own_sites_de

import clients.tools.{FakeHttpFetch, FixtureFile, ScriptedByUrlHttpFetch, WebediaVenues}
import models.{Cinema, GermanRoster, WebediaTheaterId}
import org.scalatest.{LoneElement, OptionValues}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsArray, JsObject, JsString, Json}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.de.ArsenalBerlinClient

import java.time.LocalDate

/** Edge cases of Arsenal Berlin's calendar and screening-page reads, over the recorded 2026-10-14 pages with one
 *  field of a real result (or one line of a real screening page) changed at a time. */
class ArsenalBerlinParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues with LoneElement {
  private val Today = LocalDate.of(2026, 10, 14)
  private val Dir   = "test/resources/fixtures/arsenal-berlin/www.arsenal-berlin.de"
  private val arsenal: Cinema = WebediaVenues.at(GermanRoster.theaterIdByCinema, WebediaTheaterId("A0050"))

  private val page = FixtureFile.read(s"$Dir/api/v1/search/calendar/.2b88d3e4")

  /** The recorded page's West Indies result, edited by `edit`, as the page's only result. */
  private def pageWith(edit: JsObject => JsObject): String = {
    val body    = Json.parse(page).as[JsObject]
    val data    = (body \ "content" \ "colPos0" \ 0 \ "content" \ "data" \ "documents").as[JsObject]
    val list    = (data \ "list").as[JsObject]
    val first   = (list \ "results").as[Seq[JsObject]].find(r => (r \ "title").asOpt[String].contains("West Indies, les Nègres marrons de la liberté")).value
    val edited  = data ++ Json.obj("list" -> (list ++ Json.obj("results" -> JsArray(Seq(edit(first))))))
    val column0 = (body \ "content" \ "colPos0" \ 0).as[JsObject]
    val content = (column0 \ "content").as[JsObject]
    Json.stringify(body ++ Json.obj("content" -> Json.obj("colPos0" -> JsArray(Seq(
      column0 ++ Json.obj("content" -> (content ++ Json.obj("data" -> ((content \ "data").as[JsObject] ++ Json.obj("documents" -> edited))))))))))
  }

  private def screenings(edit: JsObject => JsObject) = ArsenalBerlinClient.parsePage(pageWith(edit), Today).screenings
  private def set(field: String, value: String): JsObject => JsObject = _ ++ Json.obj(field -> JsString(value))

  private def detailOf(edit: String => String) = {
    val html = FixtureFile.read(s"$Dir/kino/filmvorfuehrung/ototo-5834")
    new ArsenalBerlinClient(new ScriptedByUrlHttpFetch(_ => edit(html)), arsenal, Today)
      .fetchFilmDetail("https://www.arsenal-berlin.de/kino/filmvorfuehrung/ototo-5834/").value
  }

  "ArsenalBerlinClient" should "name its detail group and read its own site before TMDB" in {
    val client = new ArsenalBerlinClient(new FakeHttpFetch("arsenal-berlin", strict = true), arsenal, Today)
    (client.detailGroup, client.defersTmdbResolution) shouldBe ("arsenal-berlin", false)
  }

  it should "turn each language version into the token the aggregators emit" in {
    val formats = Seq("OmdU", " omu ", "OmeU", "OV", "OF", "OmoV", "Ohne Dialog")
      .map(version => version -> screenings(set("languageVersion", version)).loneElement.format)
    formats shouldBe Seq("OmdU" -> List("OmU"), " omu " -> List("OmU"), "OmeU" -> List("OmeU"), "OV" -> List("OV"),
      "OF" -> List("OV"), "OmoV" -> List("OV"), "Ohne Dialog" -> Nil)
  }

  it should "give a programme of several films none of the facts a single film has" in {
    val one  = screenings(identity).loneElement
    val many = screenings(_ ++ Json.obj("movieTitles" -> Seq("West Indies", "Another film"))).loneElement
    (one.shared, one.year, one.runtimeMinutes, one.countries) shouldBe (false, Some(1979), Some(116), Seq("Frankreich", "Mauretanien", "Algerien"))
    one.director should not be empty
    (many.shared, many.year, many.runtimeMinutes, many.director, many.countries) shouldBe (true, None, None, Nil, Nil)
  }

  it should "keep a screening whose location is unstated, and an absolute poster and page address as they are" in {
    val kept = screenings(_ ++ Json.obj("location" -> Seq.empty[String], "url" -> "https://example.org/film/", "image" -> Json.obj("src" -> "https://example.org/p.jpg"))).loneElement
    (kept.pageUrl, kept.posterUrl) shouldBe (Some("https://example.org/film/"), Some("https://example.org/p.jpg"))
  }

  it should "read a zero running time as none" in {
    screenings(set("playingTime", "0 Min.")).loneElement.runtimeMinutes shouldBe None
  }

  it should "refuse an answer with no pagination, quoting what it answered" in {
    val body = """{"content":{"colPos0":[]}}"""
    the[IllegalStateException] thrownBy ArsenalBerlinClient.parsePage(body, Today) should have message
      s"Arsenal's calendar answered no pagination: $body"
  }

  "Its screening page" should "read the countries before the year, whatever their number, and none when there are none" in {
    detailOf(_.replace("Japan / 1960", "Frankreich / Algerien / 1979")).countries shouldBe Seq("Frankreich", "Algerien")
    val bare = detailOf(_.replace("Japan / 1960", "1960"))
    (bare.countries, bare.releaseYear) shouldBe (Nil, Some(1960))
  }

  it should "join the house's paragraphs with a blank line, and have no synopsis without any" in {
    val two = detailOf(_.replace("""<div class="text__text text__textblock"><p>""", """<div class="text__text text__textblock"><p>Erster Absatz.</p><p>"""))
    two.synopsis.value should startWith ("Erster Absatz.\n\nDer gleichnamige")
    detailOf(_.replace("text__textblock", "text__other")).synopsis shouldBe None
  }

  it should "take the production line from the first unlabelled item whose line ends in a year, past empty ones and slashes" in {
    val item = """<li class="detail-info__item"><p class="detail-info__text ">"""
    val read = detailOf(_.replace(item + "\n                                Japan", item + "</p></li>" + item + "///</p></li>" + item + "\n                                Japan"))
    (read.countries, read.releaseYear) shouldBe (Seq("Japan"), Some(1960))
  }

  "Its calendar" should "read every page after the first on threads named arsenal-berlin-pages" in {
    val recorded = new FakeHttpFetch("arsenal-berlin", strict = true)
    val threads  = new java.util.concurrent.ConcurrentHashMap[String, String]()
    new ArsenalBerlinClient(new ScriptedByUrlHttpFetch(url => { threads.put(url, Thread.currentThread.getName); recorded.get(url) }), arsenal, Today).fetch()
    import scala.jdk.CollectionConverters.*
    val later = threads.asScala.collect { case (url, thread) if url.contains("/api/v1/search/calendar/") && !url.endsWith("page%5D=1") => thread }
    later should not be empty
    all(later) should startWith ("arsenal-berlin-pages-fetch-")
  }
}
