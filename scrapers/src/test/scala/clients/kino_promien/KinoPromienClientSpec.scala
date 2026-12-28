package clients.kino_promien

import models.KinoPromien
import org.scalatest.OptionValues
import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoPromienClient

import java.time.{LocalDate, LocalDateTime}

/** Replays the recorded `kinotuchow.pl/repertuar/` listing + per-film
 *  `/movie/<slug>/` detail pages for Kino Promień (Dom Kultury, Tuchów)
 *  through the client. The schedule is Polish free text under a `Seanse:`
 *  heading with no year and day-ranges (`19 – 23 czerwca godz. 10:00, 15:00`),
 *  so the client takes a fixed `today` — pinned here to 2026-06-16, the day the
 *  fixtures were recorded — to infer the year and drop already-played dates. */
class KinoPromienClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today  = LocalDate.of(2026, 6, 16)
  private val movies = new KinoPromienClient(new FakeHttpFetch("kino-promien"), today = today).fetch()

  "KinoPromienClient" should "return a non-empty, single-cinema film list with showtimes" in {
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoPromien)
    all(movies.map(_.showtimes)) should not be empty
  }

  it should "pin a concrete film title and an expanded day-range showtime" in {
    // "19 – 23 czerwca godz. 10:00*, 15:00, 17:00" expands to a screening on
    // each day of the range × each time, with the year inferred from `today`.
    val film = movies.find(_.movie.title == "Toy Story 5").value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 19, 15, 0))
  }

  it should "drop screenings that already played before `today`" in {
    // Michael's only listed dates are 12 + 14–15 czerwca, all before 2026-06-16,
    // so it carries no upcoming screening and falls out of the list.
    movies.exists(_.movie.title == "Michael") shouldBe false
  }

  it should "report a detail page that failed, so the listing is incomplete rather than its film silently gone" in {
    val recorded = new FakeHttpFetch("kino-promien")
    val failing  = new ScriptedByUrlHttpFetch(url =>
      if url.contains("/movie/toy-story-5") then throw new java.io.IOException("detail down") else recorded.get(url))
    val (listed, reads) = services.cinemas.common.ListingReads.during(new KinoPromienClient(failing, today = today).fetch())
    listed.exists(_.movie.title == "Toy Story 5") shouldBe false
    listed should not be empty
    reads.complete shouldBe false
  }

  it should "read the detail page's facts: genres, runtime, countries, poster, synopsis, age and the release year as an upper bound" in {
    val toy = movies.find(_.movie.title == "Toy Story 5").value
    toy.movie.genres should contain allOf ("Familijny", "Komedia", "Animacja")
    toy.movie.runtimeMinutes.value shouldBe 86
    toy.movie.releaseYearUpperBound.value shouldBe 2026
    toy.movie.releaseYear shouldBe None
    toy.posterUrl.value should include("toystory5")
    toy.synopsis.value should not include "OPIS FILMU"
    movies.flatMap(_.movie.countries) should not be empty
    movies.flatMap(_.ageRating) should contain ("16+")
  }
}
