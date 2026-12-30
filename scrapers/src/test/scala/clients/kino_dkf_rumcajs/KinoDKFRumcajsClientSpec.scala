package clients.kino_dkf_rumcajs

import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import models.{CinemaMovie, KinoDKFRumcajs}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoDKFRumcajsClient

import java.time.{LocalDate, LocalDateTime}

/** Replays the recorded `rumcajs.czest.pl` WordPress blog through the client:
 *  the `repertuar` category index → newest monthly post → the per-film
 *  "D.MM Title (Sala …)" headers in its `entry-content`.
 *
 *  DKF Rumcajs is a Dyskusyjny Klub Filmowy that screens roughly weekly
 *  (Mondays at 18:00) — its programme is sparse, so the year comes off the
 *  post title and the fixed 18:00 time off the venue's stated cadence (no time
 *  is printed per line). */
class KinoDKFRumcajsClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def listing(fixture: String, today: LocalDate): Seq[CinemaMovie] =
    new KinoDKFRumcajsClient(new FakeHttpFetch(fixture), KinoDKFRumcajs, today).fetch()

  private val RecordedOn = LocalDate.of(2026, 6, 8)

  private val movies = listing("kino-dkf-rumcajs", RecordedOn)

  "KinoDKFRumcajsClient" should "return a non-empty, single-cinema film list" in {
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoDKFRumcajs)
    all(movies.map(_.showtimes)) should not be empty
  }

  it should "pin the Monday 2026-06-22 18:00 screening of \"Czarne i białe w kolorze\"" in {
    // Header line in the fixture: "22.06 Czarne i białe w kolorze – klasyka kina
    // … (Sala widowiskowa)" — room tag stripped, year from the post title,
    // 18:00 from the venue's fixed Monday slot.
    val film = movies.find(_.movie.title.startsWith("Czarne i białe w kolorze")).value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 22, 18, 0))
    film.showtimes.flatMap(_.bookingUrl) shouldBe empty
  }

  it should "capture the director off the \"Reżyseria:\" line" in {
    val film = movies.find(_.movie.title.startsWith("Czarne i białe w kolorze")).value
    film.director should contain("Jean-Jacques Annaud")
  }

  // https://www.rumcajs.czest.pl/category/repertuar on 2026-12-30: a post about one film, with no screening date,
  // sits above the newest monthly programme.
  it should "read the newest monthly programme when a post about a single film is above it" in {
    listing("kino-dkf-rumcajs-film-post", RecordedOn).map(_.movie.title) should contain("Mikey i Nicky")
  }

  it should "list nothing once every screening of the newest programme is past, the last one's day included in it" in {
    listing("kino-dkf-rumcajs", LocalDate.of(2026, 6, 29)) should not be empty
    listing("kino-dkf-rumcajs", LocalDate.of(2026, 6, 30)) shouldBe empty
    listing("kino-dkf-rumcajs-film-post", LocalDate.of(2026, 12, 30)) shouldBe empty
  }
}
