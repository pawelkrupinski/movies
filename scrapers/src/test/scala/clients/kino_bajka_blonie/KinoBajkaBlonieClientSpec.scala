package clients.kino_bajka_blonie

import clients.tools.{FailingHttpFetch, FakeHttpFetch, ScriptedByMethodHttpFetch}
import models.KinoBajkaBlonie
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoBajkaBlonieClient
import tools.HttpStatusException

import java.time.{LocalDate, LocalDateTime}

/** Replays `kino.blonie.pl` (Kino Bajka, Centrum Kultury w Błoniu) as captured on
 *  2026-09-27: the `/filmy/` and homepage listings, every linked `/film/<slug>/`
 *  page, and each screening film's `base_cinema_film_dates` POST (cursor
 *  2026-09-26, so the pinned `today` must stay 2026-09-27 for the bodies to match).
 *  Fixture directory: test/resources/fixtures/kino-centrum-kultury-blonie/ */
class KinoBajkaBlonieClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today  = LocalDate.of(2026, 9, 27)
  private val movies = new KinoBajkaBlonieClient(new FakeHttpFetch("kino-bajka-blonie"), KinoBajkaBlonie, today).fetch()

  "KinoBajkaBlonieClient" should "return every film with scheduled screenings, and none of the dateless announcements" in {
    movies.map(_.movie.title) shouldBe Seq("Lalka", "Powiedz mi, co czujesz", "Tedi i magiczna lampa", "Zapomniana wyspa")
    movies.map(_.cinema).toSet shouldBe Set(KinoBajkaBlonie)
  }

  it should "read every day past the four-day carousel from the film-dates endpoint" in {
    val film = movies.find(_.movie.title == "Zapomniana wyspa").value
    film.showtimes.map(_.dateTime) shouldBe Seq(3, 4, 6, 7, 8).flatMap { day =>
      Seq(LocalDateTime.of(2026, 10, day, 15, 0), LocalDateTime.of(2026, 10, day, 17, 0))
    }
    all(film.showtimes.map(_.bookingUrl)) shouldBe None
    all(film.showtimes.map(_.format)) shouldBe List("DUB")
    // An unrated film's age slot reads "Bez ograniczeń" — the country after it still counts.
    film.movie.countries shouldBe Seq("USA")
    film.ageRating shouldBe None
    film.movie.genres shouldBe Seq("Animacja", "Familijny", "Przygodowy")
  }

  it should "carry the film page's identity signals" in {
    val film = movies.find(_.movie.title == "Lalka").value
    film.showtimes.map(_.dateTime) should contain allOf (LocalDateTime.of(2026, 10, 3, 19, 0), LocalDateTime.of(2026, 10, 8, 19, 0))
    film.movie.rawTitle.value shouldBe "LALKA"
    film.movie.runtimeMinutes.value shouldBe 162
    film.movie.genres shouldBe Seq("Dramat", "Obyczajowy")
    film.movie.countries shouldBe Seq("POLSKA")
    film.ageRating.value shouldBe "12+"
    film.synopsis.value should startWith("Warszawa końca XIX wieku.")
    film.posterUrl.value shouldBe "https://kino.blonie.pl/wp-content/uploads/2026/09/LALKA_PLAKAT-724x1024.jpg"
    film.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=UsmL7HKwVWM"
    film.filmUrl.value shouldBe "https://kino.blonie.pl/film/lalka/"
  }

  it should "read a whole-hours runtime with no minutes part, keeping the facts around it" in {
    val page = org.jsoup.Jsoup.parse(
      """<h1>DWIE GODZINY</h1><ul class="film-meta-list">""" +
        Seq("2D napisy", "Dramat", "2 godz.", "Od lat: 12", "Francja", "Bilety: 20 zł")
          .map(f => s"""<li><span class="film-meta-list__text">$f</span></li>""").mkString + "</ul>",
      KinoBajkaBlonieClient.HomeUrl)
    val film = KinoBajkaBlonieClient.parseFilm(page, "https://kino.blonie.pl/film/dwie-godziny/",
      Seq(LocalDateTime.of(2026, 10, 3, 19, 0)), KinoBajkaBlonie).value
    film.movie.runtimeMinutes.value shouldBe 120
    film.movie.genres shouldBe Seq("Dramat")
    film.movie.countries shouldBe Seq("Francja")
    film.ageRating.value shouldBe "12+"
  }

  it should "leave countries empty when the page lists none" in {
    val film = movies.find(_.movie.title == "Tedi i magiczna lampa").value
    film.showtimes should have size 6
    film.movie.countries shouldBe empty
    film.movie.runtimeMinutes.value shouldBe 90
  }

  it should "propagate a listing failure instead of reporting an empty (white) scrape" in {
    val client = new KinoBajkaBlonieClient(new FailingHttpFetch(503), KinoBajkaBlonie, today)
    a[HttpStatusException] should be thrownBy client.fetch()
  }

  // The film pages and their film-dates POST are the ONLY source of showtimes,
  // so every one of them failing is a broken scrape, not an empty programme —
  // and an admin-ajax answer without its `data.html` (WordPress's bare "0", a
  // `{"success":false}`) is a failed read, not a film with no dates.
  private def withAjax(answer: String) = {
    val replay = new FakeHttpFetch("kino-bajka-blonie")
    new ScriptedByMethodHttpFetch(url => replay.get(url), (_, _) => answer)
  }

  it should "fail the scrape when every film-dates POST answers WordPress's bare 0" in {
    an[IllegalStateException] should be thrownBy new KinoBajkaBlonieClient(withAjax("0"), KinoBajkaBlonie, today).fetch()
  }

  it should "fail the scrape when every film-dates POST answers success:false" in {
    an[IllegalStateException] should be thrownBy
      new KinoBajkaBlonieClient(withAjax("""{"success":false}"""), KinoBajkaBlonie, today).fetch()
  }

  // ── The film page's facts by their place around the runtime, the trailer's two attributes, the failing answer ──

  private def pageOf(facts: Seq[String], extra: String) =
    org.jsoup.Jsoup.parse(s"""<h1>Film</h1><ul class="film-meta-list">${facts.map(f => s"""<li><span class="film-meta-list__text">$f</span></li>""").mkString}</ul>$extra""")

  private def filmOf(facts: Seq[String], extra: String = "") =
    KinoBajkaBlonieClient.parseFilm(pageOf(facts, extra), "https://kino.blonie.pl/film/x/", Seq(LocalDateTime.of(2026, 9, 28, 15, 0)), KinoBajkaBlonie).value

  it should "read the age and the countries after a runtime that is the page's first fact" in {
    val film = filmOf(Seq("1 godz. 50 min.", "Od lat: 12", "USA, Kanada"))
    film.movie.runtimeMinutes shouldBe Some(110)
    film.ageRating shouldBe Some("12+")
    film.movie.countries shouldBe Seq("USA", "Kanada")
    film.movie.genres shouldBe empty
  }

  it should "read no age, countries or genres from a page that states no runtime" in {
    val film = filmOf(Seq("Dubbing", "Dramat / Obyczajowy", "Od lat: 12", "USA"))
    film.movie.runtimeMinutes shouldBe None
    film.ageRating shouldBe None
    film.movie.countries shouldBe empty
    film.movie.genres shouldBe empty
  }

  it should "find the trailer in an iframe's src as well as in a data-src" in {
    val embed = "https://www.youtube-nocookie.com/embed/S_p80uNV8VI?rel=0"
    filmOf(Seq("Dubbing"), s"""<iframe src="$embed"></iframe>""").trailerUrl shouldBe filmOf(Seq("Dubbing"), s"""<iframe data-src="$embed"></iframe>""").trailerUrl
    filmOf(Seq("Dubbing"), s"""<iframe src="$embed"></iframe>""").trailerUrl shouldBe defined
  }

  it should "say what the film-dates answer was when it carries no data.html" in {
    val thrown = the [IllegalStateException] thrownBy KinoBajkaBlonieClient.showtimesOf("""{"success":false,"pad":"""" + "x" * 300 + """"}""")
    thrown.getMessage should startWith ("film-dates answer carries no data.html: {\"success\":false")
    thrown.getMessage.length shouldBe "film-dates answer carries no data.html: ".length + 200
  }

  it should "read the film pages and their dates on threads named after the listing" in {
    val recorded = new FakeHttpFetch("kino-bajka-blonie")
    val threads  = new java.util.concurrent.ConcurrentHashMap[String, String]()
    val http = new ScriptedByMethodHttpFetch(
      url => { threads.put(url, Thread.currentThread.getName); recorded.get(url) },
      (url, body) => { threads.put(body, Thread.currentThread.getName); recorded.post(url, body, "application/x-www-form-urlencoded") })
    new KinoBajkaBlonieClient(http, KinoBajkaBlonie, today).fetch()
    import scala.jdk.CollectionConverters.*
    val (dates, pages) = threads.asScala.toSeq.partition(_._1.startsWith("action="))
    val filmPages      = pages.collect { case (url, thread) if url.contains("/film/") => thread }
    filmPages should not be empty
    all(filmPages) should startWith ("kino-blonie-fetch-")
    dates should not be empty
    all(dates.map(_._2)) should startWith ("kino-blonie-dates-fetch-")
  }
}
