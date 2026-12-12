package clients.okf_iluzja

import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import models.OkfIluzja
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.OkfIluzjaClient

import java.time.LocalDateTime

/** Replays the recorded weekly repertoire page (07-06-2026 capture) through
 *  the client.  The page lists all seven days of the current week in a single
 *  server-rendered HTML response — no per-day pagination, no JavaScript.
 *  `today` is pinned so the fixture is found regardless of when the test runs.
 */
class OkfIluzjaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val http   = new FakeHttpFetch("okf-iluzja")
  private val client = new OkfIluzjaClient(http, OkfIluzja)
  // Every case only reads the parsed result, so the fixture is replayed once per suite.
  private lazy val fetched = client.fetch()

  "OkfIluzjaClient" should "return a non-empty film list" in {
    val movies = fetched
    movies should not be empty
  }

  it should "tag every film with OkfIluzja" in {
    val movies = fetched
    movies.map(_.cinema).toSet shouldBe Set(OkfIluzja)
  }

  it should "give every film at least one showtime" in {
    val movies = fetched
    all(movies.map(_.showtimes)) should not be empty
  }

  it should "pin a concrete screening: Erupcja on 2026-06-07 at 15:30" in {
    // On the 07.06 fixture, Erupcja screens at 15:30 and also on subsequent days.
    val movies  = fetched
    val erupcja = movies.find(_.movie.title == "Erupcja").value
    erupcja.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 7, 15, 30))
  }

  it should "aggregate the same film across multiple days into one CinemaMovie" in {
    val movies  = fetched
    // Erupcja appears on multiple days in the weekly fixture; it should collapse
    // into a single CinemaMovie entry with all its showtimes.
    val erupcja = movies.filter(_.movie.title == "Erupcja")
    erupcja should have size 1
    erupcja.head.showtimes.size should be >= 2
  }

  it should "strip inner programme-label spans from h3 titles" in {
    val movies = fetched
    // 'Podziemny krąg' has a POWRÓT NA EKRAN <span> inside its h3;
    // the title must be just the film name, no span text.
    val podziemny = movies.find(_.movie.title == "Podziemny krąg")
    podziemny should not be empty
  }

  it should "have no booking URLs (site has only a generic ticket page)" in {
    val movies = fetched
    movies.flatMap(_.showtimes).flatMap(_.bookingUrl) shouldBe empty
  }

  it should "read the card's \"Country | Country, year\" line as countries and production year" in {
    val film = fetched.find(_.movie.title == "Orły Republiki").value
    film.movie.countries shouldBe Seq("Szwecja", "Francja", "Dania")
    film.movie.releaseYear shouldBe Some(2025)
  }
}
