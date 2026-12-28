package clients.cineworld

import clients.tools.{FakeHttpFetch, ScriptedByMethodHttpFetch}
import models.UkRoster
import org.scalatest.{LoneElement, OptionValues}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{DetailEnricher, GatsbyBoxOfficeParser, SiteFilmId}
import services.cinemas.uk.CineworldClient
import tools.HttpFetch

import java.time.{LocalDate, LocalDateTime}
import scala.util.chaining.*

/**
 * Replays Cineworld Barnsley (`G01HN`) through [[CineworldClient]] entirely
 * from disk — the real responses recorded 2026-09-18, the day after
 * Cineworld's site relaunch onto the Webedia "box office" Gatsby platform
 * (see the client's own doc for the discovery):
 *
 *   - `page-data/sq/d/3836549025.json` — the chain-wide film catalogue
 *     (trimmed to the fields [[services.cinemas.common.GatsbyBoxOfficeParser]]
 *     reads; the live payload also carries a huge per-venue `theaters[]`/
 *     `events[]` block nothing here parses)
 *   - `api/gatsby-source-boxofficeapi/schedule.ec33ebc2.json` — the ONE call
 *     covering the client's whole 730-day horizon
 *   - four `api/gatsby-source-boxofficeapi/movies.*.json` — single-film
 *     `movies?ids=` responses, the shape the listing's details request is answered in
 *
 * The listing half of this (catalogue + schedule join, tag → format tokens,
 * expired-session dropping) is [[services.cinemas.common.GatsbyBoxOfficeClient]]'s
 * own contract, already covered by `GatsbyBoxOfficeClientSpec` against
 * Showcase — this spec's listing tests exist to confirm CineworldClient wires
 * that shared client correctly (right theaterId derived from the slug, right
 * base URL, right venue path), not to re-prove the shared parser. The DETAIL
 * tests below pin that the film details come with the listing and that no per-film page is asked for.
 */
class CineworldClientSpec extends AnyFlatSpec with Matchers with OptionValues with LoneElement {

  private val Today   = LocalDate.of(2026, 9, 18)
  private val Barnsley = "g01hn-cineworld-cinema-barnsley"
  private val fake    = new FakeHttpFetch("cineworld")

  private def client(http: HttpFetch = fake) =
    new CineworldClient(CineworldClient.listing(http, Barnsley, UkRoster("CineworldBarnsley"), today = Today))

  /** The recorded `movies?ids=` answer for one film (Cineworld's id `313481`, "How to Train Your Dragon"). */
  private def movies(id: String) = fake.get(s"https://www.cineworld.co.uk/api/gatsby-source-boxofficeapi/movies?basic=false&castingLimit=10&ids=$id")

  /** `fake` answering the listing's batched details request with `details`, and noting every URL asked. */
  private final class Asked(details: String, val urls: java.util.concurrent.ConcurrentLinkedQueue[String] = new java.util.concurrent.ConcurrentLinkedQueue[String]())
      extends ScriptedByMethodHttpFetch(
        url => { urls.add(url); if url.contains("/movies?") then details else fake.get(url) },
        (url, body) => fake.post(url, body, "application/json"))

  private lazy val films = client().fetch()
  private def film(title: String) = films.find(_.movie.title == title).value

  // ── the listing: CineworldClient composes GatsbyBoxOfficeClient correctly ──

  "fetch" should "derive the platform theaterId from the slug and join the venue's schedule against the catalogue" in {
    films.size shouldBe 61
    films.map(_.cinema).toSet shouldBe Set(UkRoster("CineworldBarnsley"))
    films.map(_.movie.title) should contain("How to Train Your Dragon")
  }

  it should "expose the venue's public cinemas page as its source URL" in {
    client().sourceUrl.value shouldBe
      "https://www.cineworld.co.uk/cinemas/g01hn-cineworld-cinema-barnsley/"
  }

  it should "carry the catalogue's poster, film page and genres" in {
    val dragon = film("How to Train Your Dragon")
    dragon.posterUrl.value shouldBe
      "https://all.web.img.acsta.net/img/cb/c1/cbc10fab7a11505fc74ff8546e3d458e.jpg"
    dragon.filmUrl.value shouldBe
      "https://www.cineworld.co.uk/films/313481-how-to-train-your-dragon"
    dragon.movie.genres shouldBe Seq("Adventure", "Fantasy", "Action")
    dragon.externalIds shouldBe Map("boxoffice" -> "313481")
  }

  it should "carry synopsis, cast, director, runtime and certificate off the listing's own details request" in {
    val dragon = new Asked(movies("313481")).pipe(h => client(h).fetch()).find(_.movie.title == "How to Train Your Dragon").value
    dragon.cast shouldBe Seq(
      "Mason Thames", "Gerard Butler", "Nico Parker", "Nick Frost", "Gabriel Howell",
      "Julian Dennison", "Bronwyn James", "Harry Trevaldwyn", "Ruth Codd", "Peter Serafinowicz")
    dragon.director shouldBe Seq("Dean DeBlois")
    dragon.movie.runtimeMinutes.value shouldBe 125   // 7500 seconds on the wire
    dragon.ageRating.value shouldBe "PG"
    dragon.synopsis.value should include("rugged isle of Berk")
  }

  it should "ask for no film page: the schedule, the catalogue and the batched details are its whole scrape" in {
    val asked = new Asked(movies("313481"))
    client(asked).fetch()
    val paths = asked.urls.toArray.map(u => java.net.URI.create(u.toString).getPath).toSet
    paths shouldBe Set("/page-data/sq/d/3836549025.json", "/api/gatsby-source-boxofficeapi/schedule", "/api/gatsby-source-boxofficeapi/movies")
  }

  it should "not be a detail enricher, which would ask cineworld.co.uk for each film's details once more" in {
    client() should not be a [DetailEnricher]
  }

  it should "translate the new premium-format tags this platform's Cineworld deployment adds (4DX, ScreenX, Infinity Vision, 4K)" in {
    // Barnsley's own 4DX+Laser 3D screening.
    film("How to Train Your Dragon").showtimes.loneElement.format shouldBe List("3D", "4DX", "LASER")
    film("Resident Evil").showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 9, 19, 17, 40)).value
      .format shouldBe List("2D", "SCREENX", "LASER")
    film("Avengers: Endgame (Re-Release)").showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 9, 25, 11, 20)).value
      .format shouldBe List("3D", "4DX", "INFINITY", "LASER")
    film("The Secret World of Arrietty 4K").showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 10, 14, 17, 0)).value
      .format shouldBe List("2D", "IMAX", "LASER", "4K", "SUB")
  }

  it should "badge a foreign-language screening's spoken language alongside its subtitle marker" in {
    film("Hanuman Ansh").showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 9, 20, 19, 20)).value
      .format shouldBe List("2D", "LASER", "SUB", "HINDI")
  }

  // ── the details, as the listing reads the recorded `movies?ids=` answers ──

  "the film details" should "read a different film's certificate off the same endpoint shape" in {
    GatsbyBoxOfficeParser.parseDetails(movies("34193"))(SiteFilmId("34193")).certificate.value shouldBe "15"
  }

  it should "leave certificate and runtime unset for a film the platform hasn't rated or timed yet" in {
    val detail = GatsbyBoxOfficeParser.parseDetails(movies("1000050581"))(SiteFilmId("1000050581"))
    detail.certificate shouldBe None
    detail.runtimeMinutes shouldBe None
  }
}
