package clients.pionier

import org.scalatest.OptionValues
import clients.tools.{FakeHttpFetch, PatchedHttpFetch}
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import models.KinoPionier
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.PionierClient

import java.time.LocalDateTime

/** Replays Kino Pionier 1907's recorded `/repertuar/` page (06-06-2026 capture,
 *  the whole programme on one page — no pagination) through the client. The
 *  page is a flat `div.repertuar-list` where `h2.naglowek[id=dzien_YYYY-MM-DD]`
 *  day headings and `div.event_box` screenings are SIBLINGS, so the parser
 *  carries the heading's date forward onto the boxes that follow it. The pinned
 *  06-07 screening verifies that carry-forward anchor, and the room + biletomat
 *  booking URL prove the per-box fields land. */
class PionierClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val http = new FakeHttpFetch("szczecin")

  "PionierClient" should "parse the whole-programme repertoire list" in {
    val movies = new PionierClient(http, KinoPionier).fetch()

    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoPionier)

    // The capture holds 48 distinct films / 104 screenings spanning
    // 07-06-2026 → 15-08-2026; every film carries at least one slot. (The two
    // event_boxes with no biletomat link still count as bookless screenings.)
    movies should have size 48
    all(movies.map(_.showtimes)) should not be empty
    movies.flatMap(_.showtimes) should have size 104
    movies.flatMap(_.showtimes).map(_.dateTime.getYear).toSet shouldBe Set(2026)
  }

  it should "resolve each screening's date from the carried-forward day heading" in {
    val movies = new PionierClient(http, KinoPionier).fetch()

    // The day's first box ("OSTATNIA SESJA W PARYŻU", 13:00) inherits the
    // 2026-06-07 heading that precedes it as a sibling node.
    val first = movies.find(_.movie.title == "OSTATNIA SESJA W PARYŻU").value
    val slot  = first.showtimes.find(_.dateTime == LocalDateTime.of(2026, 6, 7, 13, 0)).value
    slot.room.value shouldBe "Sala Czerwona"
    slot.bookingUrl.value should startWith("https://biletomat.pl/embedded/rezerwacja/")
  }

  it should "expose each film's /event/ page as filmUrl for deferred detail" in {
    val movies = new PionierClient(http, KinoPionier).fetch()
    movies.flatMap(_.filmUrl) should not be empty
    all(movies.flatMap(_.filmUrl).map(_.startsWith("https://pionier1907.pl/event/"))) shouldBe true
  }

  // ── Per-film detail page (deferred enrichment) ─────────────────────────────

  private val client = new PionierClient(http, KinoPionier)

  it should "harvest the production year off the event page so a yearless arthouse title can resolve" in {
    // "Federico Fellini: Słodkie życie" — the bare title "Słodkie życie" collides
    // with a 2024 TMDB film, so without the year the row is tmdbNoMatch. The event
    // page carries `Rok: 1960`, which breaks the collision. This is the fix.
    val detail = client.fetchFilmDetail("https://pionier1907.pl/event/federico-fellini-slodkie-zycie").value
    detail.releaseYear    shouldBe Some(1960)
    detail.countries      shouldBe Seq("Włochy", "Francja")
    detail.runtimeMinutes shouldBe Some(176)
    detail.cast           should contain allOf ("Marcello Mastroianni", "Anita Ekberg")
    // This film leaves Reżyseria blank (credits everything to Scenariusz), so the
    // director field is empty — the year alone still resolves it.
    detail.director shouldBe empty
  }

  it should "harvest director, year, countries, genre, cast, runtime and synopsis when the page populates them" in {
    val detail = client.fetchFilmDetail("https://pionier1907.pl/event/ojczyzna").value
    detail.director       shouldBe Seq("Paweł Pawlikowski")
    detail.releaseYear    shouldBe Some(2026)
    detail.genres         shouldBe Seq("dramat")
    detail.countries      shouldBe Seq("Francja", "Niemcy", "Polska", "Włochy")
    detail.runtimeMinutes shouldBe Some(82) // "1h 22min"
    detail.cast           should contain allOf ("Sandra Hüller", "August Diehl")
    // Synopsis lives in its own <p> here (no awards interleaving), so it is read.
    detail.synopsis.value should startWith("„Ojczyzna")
  }

  it should "recover the year from the Produkcja field when there is no separate Rok field" in {
    // The Fellini-retrospective pages fold the year into Produkcja
    // ("Włochy, Francja, 1957") and carry no `Rok:` line. The year must still be
    // read, and it must NOT leak into the country list.
    val detail = client.fetchFilmDetail("https://pionier1907.pl/event/federico-fellini-noce-cabirii").value
    detail.releaseYear shouldBe Some(1957)
    detail.countries   shouldBe Seq("Włochy", "Francja")
    detail.director    shouldBe Seq("Federico Fellini")
    detail.runtimeMinutes shouldBe Some(110) // "110’" (prime, not "min")
    detail.originalTitle  shouldBe Some("Le notti di Cabiria")
  }

  it should "return None when the detail-page fetch fails (no fixture)" in {
    client.fetchFilmDetail("https://pionier1907.pl/event/nie-ma-takiego-filmu") shouldBe None
  }

  it should "group its film details under its own name" in {
    new PionierClient(http, KinoPionier).detailGroup shouldBe "kino-pionier"
  }

  // ── The repertoire page with one doctored box ──────────────────────────────

  private def withPage(edit: String => String): PionierClient =
    new PionierClient(new PatchedHttpFetch(http)({ case PionierClient.PageUrl => edit(http.get(PionierClient.PageUrl)) }), KinoPionier)

  private val FirstTicket = """<a href="[^"]*" class="bilet"""".r

  private def firstSlot(client: PionierClient) =
    client.fetch().find(_.movie.title == "OSTATNIA SESJA W PARYŻU").value.showtimes.find(_.dateTime == LocalDateTime.of(2026, 6, 7, 13, 0)).value

  it should "read a child of the list only when it is an event box" in {
    val notABox = withPage(_.replaceFirst("""class="event_box"""", """class="event_box_retired""""))
    notABox.fetch().flatMap(_.showtimes) should have size 103
  }

  it should "give a screening no booking when its ticket link points nowhere" in {
    firstSlot(withPage(FirstTicket.replaceFirstIn(_, """<a href="#" class="bilet""""))).bookingUrl shouldBe None
    firstSlot(withPage(FirstTicket.replaceFirstIn(_, """<a href="" class="bilet""""))).bookingUrl shouldBe None
  }

  it should "read the labels of a page whose lines are paragraphs with no line break between them" in {
    val url    = "https://pionier1907.pl/event/two-paragraphs"
    val page   = """<html><body><div class="col-lg-9"><h1>T</h1><p>Reżyseria: Jan Kowalski</p><p>Rok: 2020</p></div></body></html>"""
    val detail = new PionierClient(new PatchedHttpFetch(http)({ case `url` => page }), KinoPionier).fetchFilmDetail(url).value
    detail.director    shouldBe Seq("Jan Kowalski")
    detail.releaseYear shouldBe Some(2020)
  }

  "PionierClient.labelledValuesOf" should "read each known label's value off its line, keyed by the lower-cased label" in {
    PionierClient.labelledValuesOf(Seq("Reżyseria: Federico Fellini", "TYTUŁ ORYGINALNY : La Strada", "Rok: 1954")) shouldBe Map(
      "reżyseria" -> "Federico Fellini", "tytuł oryginalny" -> "La Strada", "rok" -> "1954")
  }

  it should "keep the value after the first colon, whole, and the first occurrence of a label" in {
    PionierClient.labelledValuesOf(Seq("Czas trwania: 1h: 22min", "Czas trwania: 90 min")) shouldBe Map("czas trwania" -> "1h: 22min")
  }

  it should "skip a line with no label, an unknown label, or no value" in {
    PionierClient.labelledValuesOf(Seq(": no label", "Muzyka: Nino Rota", "Obsada:   ", "no colon at all")) shouldBe empty
  }

  "PionierClient.synopsisOf" should "join the paragraphs of prose, over 80 characters and free of metadata markers, by blank lines" in {
    val first  = "a" * 81
    val second = "b" * 120
    PionierClient.synopsisOf(Seq(first, "short", "Reżyseria: " + "c" * 100, second)) shouldBe Some(s"$first\n\n$second")
  }

  it should "not take a paragraph of exactly 80 characters, and give none when nothing qualifies" in {
    PionierClient.synopsisOf(Seq("a" * 80)) shouldBe None
    PionierClient.synopsisOf(Nil) shouldBe None
  }

  "PionierClient.parseRuntime" should "read minutes, hours, and hours with minutes, spaced or not" in {
    PionierClient.parseRuntime("108 min.") shouldBe Some(108)
    PionierClient.parseRuntime("2h") shouldBe Some(120)
    PionierClient.parseRuntime("1h 22min") shouldBe Some(82)
    PionierClient.parseRuntime("1 h 22 min") shouldBe Some(82)
    PionierClient.parseRuntime("12h") shouldBe None
  }
}
