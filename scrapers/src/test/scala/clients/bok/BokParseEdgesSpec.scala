package clients.bok

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import models.{CinemaMovie, KinoNaBoku}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.BokClient
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.HttpFetch

import java.time.LocalDate

/** Mutation-targeted edges of [[BokClient]]: the recorded Kino na Boku week (the listing, its day tabs and film pages)
 *  with one page value cut or edited -- the "Dziś" tab, a card's times or slug, a film page's director, countries and
 *  description -- read through the same client. */
class BokParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today    = LocalDate.of(2026, 6, 6)
  private val recorded = new FakeHttpFetch("kino-na-boku")
  private val Dziś     = """<a href="/kino-na-boku" class="day btn flex-center h-100 active btn-dark">"""

  /** The recorded site, every page it serves passed through `edit` (its URL and body) first. */
  private def edited(edit: (String, String) => String): HttpFetch =
    new ScriptedByUrlHttpFetch(url => edit(url, recorded.get(url)))

  private def fetch(http: HttpFetch): Seq[CinemaMovie] =
    new BokClient(http, "kino-na-boku", KinoNaBoku, today, titles = titleNormalizer).fetch()

  private lazy val whole = fetch(recorded)
  private def film(movies: Seq[CinemaMovie], title: String) = movies.find(_.movie.title == title).value

  "BokClient" should "key its source by host and listing path, one per screen" in {
    new BokClient(recorded, "kino-na-boku", KinoNaBoku, today, titles = titleNormalizer).sourceKey.value should endWith("/kino-na-boku")
  }

  it should "link each film to its own page and read its director, countries and description" in {
    val drzewo = film(whole, "Drzewo magii")
    drzewo.filmUrl.value shouldBe "https://bok.waw.pl/kino-na-boku/drzewo-magii"
    drzewo.director shouldBe Seq("Simon Farnaby")
    drzewo.movie.countries shouldBe Seq("Wielka Brytania")
    drzewo.synopsis.value should startWith("„Drzewo magii” to spektakularna")
  }

  it should "read a description of 21 characters and none of 20" in {
    val description = """<meta name="description" content="[^"]*"""".r
    def synopsisWith(text: String) = film(fetch(edited((url, body) =>
      if url.endsWith("/kino-na-boku/drzewo-magii") then
        description.replaceAllIn(body, java.util.regex.Matcher.quoteReplacement(s"""<meta name="description" content="$text""""))
      else body)), "Drzewo magii").synopsis
    synopsisWith("a" * 21) shouldBe Some("a" * 21)
    synopsisWith("a" * 20) shouldBe None
  }

  // ── the day tabs ────────────────────────────────────────────────────────────────────────────────────────────────

  it should "read the same week with no \"Dziś\" tab, the listing still being today's" in {
    fetch(edited((_, body) => body.replace(Dziś, Dziś.replace("class=\"day", "class=\"no-day")))) shouldBe whole
  }

  it should "read only the listing, as today's, when the page has no day tabs" in {
    val onlyToday = fetch(edited((_, body) => body.replace("class=\"day ", "class=\"no-day ")))
    onlyToday should not be empty
    onlyToday.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct shouldBe Seq(today)
  }

  // ── the cards ───────────────────────────────────────────────────────────────────────────────────────────────────

  /** The recorded week with every card of `slug` (on the listing and the day pages) passed through `change`. */
  private def withCard(slug: String)(change: String => String): Seq[CinemaMovie] = {
    val card = s"""(?s)<a href="/kino-na-boku/$slug"[^>]*class="movie-list.*?</a>""".r
    fetch(edited((url, body) =>
      if url.contains("kino-na-boku/") then body
      else card.replaceAllIn(body, m => java.util.regex.Matcher.quoteReplacement(change(m.matched)))))
  }

  it should "drop a card with no times, however its slug and title read" in {
    val without = withCard("drzewo-magii")(_.replace("movieshow-list-movie-descr", "x-descr"))
    without.map(_.movie.title) should not contain "Drzewo magii"
    without.size shouldBe whole.size - 1
  }

  it should "drop a card whose slug is no lower-case word, though it has times" in {
    val upper = withCard("drzewo-magii")(_.replace("""href="/kino-na-boku/drzewo-magii"""", """href="/kino-na-boku/Drzewo-magii""""))
    upper.map(_.movie.title) should not contain "Drzewo magii"
  }

  it should "read a card linked with a doubled slash by its bare slug" in {
    val doubled = withCard("drzewo-magii")(_.replace("""href="/kino-na-boku/drzewo-magii"""", """href="/kino-na-boku//drzewo-magii""""))
    film(doubled, "Drzewo magii").filmUrl.value shouldBe "https://bok.waw.pl/kino-na-boku/drzewo-magii"
  }

  it should "read the day pages and the film pages on threads named for each" in {
    val threads = new java.util.concurrent.ConcurrentHashMap[String, String]()
    fetch(new ScriptedByUrlHttpFetch(url => { threads.put(url, Thread.currentThread.getName); recorded.get(url) }))
    threads.get("https://bok.waw.pl/kino-na-boku,ts:1780869600") should startWith("bok-days")
    threads.get("https://bok.waw.pl/kino-na-boku/drzewo-magii") should startWith("bok-films")
  }

  it should "read a film's director from its own row, and none when the page has no director row" in {
    val withoutDirector = fetch(edited((url, body) =>
      if url.endsWith("/kino-na-boku/drzewo-magii") then body.replace("Reżyseria:", "Reżyser:") else body))
    film(withoutDirector, "Drzewo magii").director shouldBe Nil
  }
}
