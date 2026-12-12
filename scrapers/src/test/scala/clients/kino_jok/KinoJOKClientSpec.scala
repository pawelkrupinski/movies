package clients.kino_jok

import org.scalatest.OptionValues
import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import models.KinoJOK
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoJOKClient

import java.nio.file.{Files, Paths}
import java.time.{LocalDate, LocalDateTime}

/** Replays the recorded `wp-json/tribe/events/v1/events?categories=kino`
 *  response for Janowski Ośrodek Kultury (Janów Lubelski) through the
 *  client. Each JSON event is a multi-day run at one time of day
 *  (`start_date`/`end_date` span the run, not one row per showing) — the
 *  client expands that into a showtime per day via `ScrapeDates.dailyRange`. The response was recorded for a query
 *  from 2026-09-23 and is filed under the query the client asks now, from two weeks earlier: its first run starts
 *  10-02, so the earlier start adds nothing it would have held. */
class KinoJOKClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today  = LocalDateTime.of(2026, 9, 23, 0, 0).toLocalDate
  private val movies = new KinoJOKClient(new FakeHttpFetch("kino-jok"), today = today).fetch()

  "KinoJOKClient" should "return a non-empty, single-cinema film list" in {
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoJOK)
    all(movies.map(_.showtimes)) should not be empty
  }

  it should "expand a multi-day run into one showtime per day, at the run's time of day" in {
    val film = movies.find(_.movie.title == "Minionki i straszydła").value
    film.showtimes.map(_.dateTime) should contain allOf (
      LocalDateTime.of(2026, 10, 2, 16, 0), LocalDateTime.of(2026, 10, 3, 16, 0), LocalDateTime.of(2026, 10, 4, 16, 0)
    )
  }

  it should "keep a second concurrent film at its own time, distinct from the first" in {
    val film = movies.find(_.movie.title == "Totalna magia 2").value
    film.showtimes.map(_.dateTime) should contain (LocalDateTime.of(2026, 10, 2, 18, 0))
  }

  it should "carry the event's own page as the film URL, with no booking link (door sales only)" in {
    val film = movies.find(_.movie.title == "Minionki i straszydła").value
    film.filmUrl.value shouldBe "https://jokjanow.pl/wydarzenia/minionki-i-straszydla/"
    all(film.showtimes.map(_.bookingUrl)) shouldBe None
  }

  it should "merge two separate runs of the same title into one film" in {
    val film = movies.find(_.movie.title == "Lalka").value
    film.showtimes.map(_.dateTime.toLocalDate.toString) should contain allOf ("2026-10-09", "2026-10-17")
  }

  // The Events Calendar's `start_date` keeps only events that START on or after it, so a run that began yesterday is
  // gone from a query starting today, with the rest of its days. On 2026-12-12 all three of the venue's runs (12-11 to
  // 12-13) were: the venue read nothing from 12-11 23:19 UTC on. Both answers below are the live endpoint's at 2026-12-12
  // 08:15 UTC: no events from 12-12, these three from 11-28 (`kino-jok-runs/events-from-2026-11-28.json`).
  it should "keep the rest of a run that began before today" in {
    val runs  = new String(Files.readAllBytes(Paths.get("test/resources/fixtures/kino-jok-runs/events-from-2026-11-28.json")), "UTF-8")
    val asked = scala.collection.mutable.ArrayBuffer.empty[String]
    val http  = new ScriptedByUrlHttpFetch(url => {
      asked += url
      val from = "start_date=([0-9-]+)".r.findFirstMatchIn(url).map(m => LocalDate.parse(m.group(1))).value
      if (from.isAfter(LocalDate.of(2026, 12, 11))) """{"events":[],"rest_url":"","total":0,"total_pages":0}""" else runs
    })
    val found = new KinoJOKClient(http, today = LocalDate.of(2026, 12, 12)).fetch()
    asked should have size 1
    found.map(_.movie.title).toSet shouldBe Set("Hokus: Królestwo magii", "Ebenezer Scrooge. Opowieść wigilijna")
    found.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted shouldBe Seq(LocalDate.of(2026, 12, 12), LocalDate.of(2026, 12, 13))
    found.find(_.movie.title == "Ebenezer Scrooge. Opowieść wigilijna").value.showtimes.map(_.dateTime) shouldBe
      Seq(LocalDateTime.of(2026, 12, 12, 18, 0), LocalDateTime.of(2026, 12, 13, 18, 0))
  }

  it should "read the poster, the facts line and the version note off the event" in {
    val film = movies.find(_.movie.title == "Minionki i straszydła").value
    film.posterUrl shouldBe Some("https://jokjanow.pl/wp-content/uploads/2026/08/8239307.10.webp")
    film.movie.countries shouldBe Seq("USA")
    film.movie.releaseYear shouldBe Some(2026)
    film.movie.genres shouldBe Seq("Przygodowy", "Animacja")
    film.movie.runtimeMinutes shouldBe Some(90)
    film.ageRating shouldBe None // "b/o"
    all(film.showtimes.map(_.format)) shouldBe List("DUB")
  }

  it should "read the age and a genre with a dotted abbreviation" in {
    val film = movies.find(_.movie.title == "Totalna magia 2").value
    film.ageRating shouldBe Some("12+")
    film.movie.genres shouldBe Seq("Fantasy", "Kom. romantyczna")
    film.movie.runtimeMinutes shouldBe Some(110)
    all(film.showtimes.map(_.format)) shouldBe List("NAP")
  }
}
