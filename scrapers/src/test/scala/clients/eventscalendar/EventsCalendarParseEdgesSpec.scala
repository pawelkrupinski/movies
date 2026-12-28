package clients.eventscalendar

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.uk.EventsCalendarCinemaParser

import java.time.LocalDate

/** Mutation-targeted edges of [[EventsCalendarCinemaParser]]: the recorded Totnes, Malvern and Leatherhead calendar pages
 *  with one event's description edited (an italic note, a label's comment node, a second paragraph), read through the parser. */
class EventsCalendarParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val recorded = new FakeHttpFetch("events-calendar")
  private val events   = "wp-json/tribe/events/v1/events"
  private val totnes   = recorded.get(s"https://totnescinema.co.uk/03/$events?per_page=50&start_date=2026-12-05&page=1")
  private val malvern  = recorded.get(s"https://www.visitthemalverns.org/$events?per_page=50&start_date=2026-12-06&page=2&categories=cinema")
  private val leather  = recorded.get(s"https://theleatherheadtheatre.com/$events?per_page=50&start_date=2026-12-06&page=1&categories=cinema")

  /** The page with the event `id` passed through `change`. */
  private def edited(page: String, id: Long)(change: JsObject => JsObject): String = {
    val all = Json.parse(page).as[JsObject]
    val changed = (all \ "events").as[Seq[JsObject]].map(e => if (e \ "id").as[Long] == id then change(e) else e)
    Json.stringify(all + ("events" -> JsArray(changed)))
  }

  private def describing(page: String, id: Long)(change: String => String): String =
    edited(page, id)(e => e + ("description" -> JsString(change((e \ "description").as[String]))))

  private def read(page: String, venue: String, from: LocalDate): Seq[CinemaMovie] =
    EventsCalendarCinemaParser.films(Seq(page), UkRoster(venue), from)

  private def totnesFilms(page: String) = read(page, "TotnesCinema", LocalDate.of(2026, 12, 5))
  private def horse(page: String = totnes) = totnesFilms(page).find(_.movie.title == "WILD HORSE NINE").value
  private val horseEvent = 30205L

  "EventsCalendarCinemaParser.films" should "refuse an answer with no events, naming what changed" in {
    val e = intercept[IllegalStateException](EventsCalendarCinemaParser.films(Seq("""{"total_pages":1}"""), UkRoster("TotnesCinema"), LocalDate.of(2026, 12, 5)))
    e.getMessage should include("no 'events'")
  }

  it should "give a film's own words as its paragraphs one to a line, up to the venue's notes" in {
    horse().synopsis.value shouldBe
      "Director Martin McDonagh continues to mine the absurdities and complexities of male relationships in a film that brims with energy and is sure to delight.\n" +
      "On the cusp of dictator Augusto Pinochet taking power in Chile, a trio of CIA agents snipe and bicker as they await the ‘go’ date on their part in yet another military coup. However, against the stunning natural beauty and mysterious ancient artefacts of Easter Island, their plan starts to unravel.\n" +
      "John Malkovich’s peerless performance chimes beautifully with co-stars Sam Rockwell and Steve Buscemi, who together bring McDonagh’s brilliantly acerbic and witty script hilariously to life."
  }

  it should "end the film's words at an italic line, whatever it says" in {
    val noted = describing(totnes, horseEvent)(_.replace("<p>On the cusp", "<p><em>A venue note</em></p>\n<p>On the cusp"))
    horse(noted).synopsis.value should (startWith("Director Martin McDonagh") and endWith("sure to delight."))
  }

  it should "keep a paragraph that merely opens in italics among the film's words" in {
    val opened = describing(totnes, horseEvent)(_.replace("<p>Director Martin McDonagh", "<p><em>Director</em> Martin McDonagh"))
    horse(opened).synopsis.value should (startWith("Director Martin McDonagh") and include("On the cusp"))
  }

  it should "read a film whose event has no description, without words, credits or trailer" in {
    val bare = horse(edited(totnes, horseEvent)(_ - "description"))
    (bare.synopsis, bare.cast, bare.director, bare.trailerUrl) shouldBe ((None, Nil, Nil, None))
  }

  it should "read a bold label's value past a comment node, and a film whose certificate only a label types" in {
    val commented = describing(malvern, 10025485L)(_.replaceFirst("(</strong>)(1hr 46mins)", "$1<!-- note -->$2"))
    def hexed(page: String) = read(page, "MalvernTheatres", LocalDate.of(2026, 12, 6)).find(_.movie.title == "Hexed").value
    hexed(malvern).movie.runtimeMinutes shouldBe Some(106)
    commented should not be malvern
    hexed(commented).movie.runtimeMinutes shouldBe Some(106)
    val untitled = edited(malvern, 10025485L)(e => e + ("title" -> JsString("Hexed")))
    hexed(untitled).ageRating shouldBe Some("PG")
    hexed(untitled).showtimes should have size hexed(malvern).showtimes.size   // the edited event is still a film, not dropped
  }

  it should "read a bold label's value from an element after it, and no running time from a value that is none" in {
    def hexed(page: String) = read(page, "MalvernTheatres", LocalDate.of(2026, 12, 6)).find(_.movie.title == "Hexed").value
    val wrapped = describing(malvern, 10025485L)(_.replaceFirst("(</strong>)(1hr 46mins)", "$1<span>$2</span>"))
    wrapped should not be malvern
    hexed(wrapped).movie.runtimeMinutes shouldBe Some(106)
    val unsaid = describing(describing(malvern, 10025485L)(_.replaceFirst("1hr 46mins", "to be confirmed")), 10025486L)(_.replaceFirst("1hr 46mins", "to be confirmed"))
    unsaid should not be malvern
    hexed(unsaid).movie.runtimeMinutes shouldBe None
  }

  it should "join the paragraphs of a page-builder description one to a line" in {
    val second = describing(leather, 21915L)(_.replace("""<p style="text-align: left;"><strong>Running Time""", """<p>A second paragraph.</p><p style="text-align: left;"><strong>Running Time"""))
    val ebenezer = read(second, "LeatherheadTheatreCinemaLeatherhead", LocalDate.of(2026, 12, 6)).find(_.movie.title == "Ebenezer").value
    ebenezer.synopsis.value should endWith("in search of redemption.\nA second paragraph.")
  }
}
