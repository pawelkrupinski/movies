package clients.filmweb_showtimes

import models.{KinoTatry, Multikino}
import org.scalatest.OptionValues
import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.SourceUrlResolution
import services.cinemas.pl.{FilmwebCinemaId, FilmwebShowtimesClient}

import java.time.{LocalDate, LocalDateTime}

/** Replays a recorded Filmweb JSON-API capture (Poznań Multikino, cinemaId 633,
 *  date 2026-06-07) through the client. The capture is that date's seances
 *  (folded into the undated `/seances` response the client requests) plus a
 *  `/title/{id}/info` per film on it, so the fixture set is bounded.
 *
 *  Asserts the JSON-API path the old `FilmwebClient.fetch()` used still
 *  resolves: films assembled per id, every row tagged with the injected cinema,
 *  showtimes carrying the right `LocalDateTime`s, the per-hour `orderLinks`
 *  becoming `bookingUrl`s, and the `dubbing`/`subtitles` flag surfacing as a
 *  DUB/NAP format token. Fixtures recorded via the seances + title/info
 *  endpoints under www.filmweb.pl/api/v1. */
class FilmwebShowtimesClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val captureDate = LocalDate.of(2026, 6, 7)
  private val http        = new FakeHttpFetch("filmweb-showtimes")
  private val client      = new FilmwebShowtimesClient(http, FilmwebCinemaId(633), Multikino)
  // Every case only reads the parsed result, so the fixture is replayed once per suite.
  private lazy val fetched = client.fetch()

  "FilmwebShowtimesClient" should "assemble films from the seances + title/info JSON API" in {
    val movies = fetched

    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(Multikino)

    // Every film carries at least one showtime, all on the capture date, and a
    // canonical Filmweb film URL + externalId.
    all(movies.map(_.showtimes)) should not be empty
    movies.flatMap(_.showtimes).map(_.dateTime.toLocalDate).toSet shouldBe Set(captureDate)
    all(movies.map(_.filmUrl.value)) should startWith("https://www.filmweb.pl/film/")
    all(movies.map(_.externalIds.keySet)) should contain("filmweb")
  }

  it should "carry booking links from orderLinks and format tokens from the version flag" in {
    val movies    = fetched
    val showtimes = movies.flatMap(_.showtimes)

    showtimes.flatMap(_.bookingUrl)
      .exists(_.startsWith("https://www.multikino.pl/rezerwacja-biletow/")) shouldBe true
    showtimes.flatMap(_.format).toSet should contain allOf ("DUB", "NAP")
  }

  // A seance Filmweb flags `3D` (film 10046150, 7 June 13:40-19:40, dubbed) is a 3D screening.
  it should "carry the 3D flag of a seance as the 3D format token, before its version" in {
    val threeD = fetched.flatMap(_.showtimes).filter(_.format.contains("3D"))
    threeD should not be empty
    all(threeD.map(_.format)) shouldBe List("3D", "DUB")
    fetched.flatMap(_.showtimes).filterNot(_.format.contains("3D")).flatMap(_.format) should not contain "3D"
  }

  it should "pin a concrete (title, dateTime) from the capture" in {
    val movies = fetched

    // Filmweb id 582 → "Kosmiczny mecz" (Space Jam), screened 13:00, dubbed (DUB),
    // with a Multikino booking deep-link.
    val spaceJam = movies.find(_.movie.title == "Kosmiczny mecz").value
    spaceJam.cinema shouldBe Multikino
    spaceJam.externalIds("filmweb") shouldBe "582"

    val thirteen = spaceJam.showtimes.find(_.dateTime == LocalDateTime.of(2026, 6, 7, 13, 0)).value
    thirteen.format should contain("DUB")
    thirteen.bookingUrl.value should startWith("https://www.multikino.pl/rezerwacja-biletow/")
  }

  it should "build the poster on Filmweb's film-poster bucket, at the 500×720 size" in {
    // posterPath "/05/82/582/6932869_1.$.jpg". The `ppo` bucket every poster was built on
    // answers 403 AccessDenied for all of them (checked 2026-09-24); `fpo` serves them, and size
    // 3 is 500×720 where size 2 is a 140×200 thumbnail.
    fetched.find(_.movie.title == "Kosmiczny mecz").value.posterUrl shouldBe
      Some("https://fwcdn.pl/fpo/05/82/582/6932869_1.3.jpg")
  }

  it should "carry Filmweb's originalTitle as a TMDB hint, but only when it differs from the title" in {
    val movies = fetched

    // Filmweb id 582 → Polish title "Kosmiczny mecz" but originalTitle "Space Jam":
    // the international title is a strong TMDB-resolution hint for non-Polish films.
    movies.find(_.movie.title == "Kosmiczny mecz").value.movie.originalTitle.value shouldBe "Space Jam"

    // Filmweb id 10016294 → "Pucio", where Filmweb echoes the Polish title as the
    // originalTitle. Redundant, so the client drops it rather than storing a copy.
    movies.find(_.movie.title == "Pucio").value.movie.originalTitle shouldBe None
  }

  // ── a title/info page that fails ─────────────────────────────────────────
  // The info page only enriches a seance; a film whose seance carries its own title is still
  // listed when the page fails, so the failure must not leave the listing incomplete (that kept
  // the venue from ever pruning while one film's info kept failing). An untitled film IS dropped,
  // and its failed page does make the listing incomplete.

  private def withFailingInfo(titled: Boolean) = new ScriptedByUrlHttpFetch(url =>
      if url.contains("/title/582/info") then throw new java.io.IOException("info down")
      else if titled && url.contains("/seances") then http.get(url).replace("{\"film\":582,", "{\"film\":582,\"title\":\"Kosmiczny mecz\",")
      else http.get(url))

  "FilmwebShowtimesClient with a failing title/info page" should "keep the listing complete when the seance names the film itself" in {
    val (movies, reads) = services.cinemas.common.ListingReads.during(
      new FilmwebShowtimesClient(withFailingInfo(titled = true), FilmwebCinemaId(633), Multikino).fetch())
    movies.map(_.movie.title) should contain ("Kosmiczny mecz")
    reads.complete shouldBe true
  }

  it should "leave the listing incomplete when the film it drops had no title of its own" in {
    val (movies, reads) = services.cinemas.common.ListingReads.during(
      new FilmwebShowtimesClient(withFailingInfo(titled = false), FilmwebCinemaId(633), Multikino).fetch())
    movies.flatMap(_.externalIds.get("filmweb")) should not contain "582"
    reads.complete shouldBe false
  }

  "parseFilmInfo" should "read an empty body (Filmweb's 204 for an id it has no info for) as no info, not a failed page" in {
    client.parseFilmInfo("") shouldBe None
  }

  // ── /uptime source link ──────────────────────────────────────────────────
  // The cinema name on /uptime links to Filmweb's canonical, browser-renderable
  // showtimes page. Only the numeric id is in our model, so the city + name are
  // resolved from `/cinema/<id>/info` at boot and slugged the way Filmweb does.

  "canonicalSourceUrl" should "build Filmweb's exact canonical URL (encoded city/name + id)" in {
    // Matches the live page byte-for-byte (ń→%C5%84, space→+).
    FilmwebShowtimesClient.canonicalSourceUrl("Gdyńskie Centrum Filmowe", "Gdynia", FilmwebCinemaId(1904)) shouldBe
      "https://www.filmweb.pl/showtimes/Gdynia/Gdy%C5%84skie+Centrum+Filmowe-1904"
  }

  "resolveSourceUrl" should "resolve the canonical link from the venue's /info endpoint" in {
    // Replays the recorded /api/v1/cinema/633/info ({name:"Multikino Stary Browar", city:"Poznań"}).
    client.resolveSourceUrl().value shouldBe
      "https://www.filmweb.pl/showtimes/Pozna%C5%84/Multikino+Stary+Browar-633"
  }

  it should "yield None (keeping the /cinema/-<id> fallback) when /info fails" in {
    // cinemaId 4242 has no recorded /info fixture → the fetch throws → tolerant None.
    val noInfo = new FilmwebShowtimesClient(http, FilmwebCinemaId(4242), KinoTatry)
    noInfo.resolveSourceUrl() shouldBe None
  }

  "SourceUrlResolution" should "map each resolvable venue to its canonical link, dropping failures" in {
    val ok   = new FilmwebShowtimesClient(http, FilmwebCinemaId(633), Multikino)
    val fail = new FilmwebShowtimesClient(http, FilmwebCinemaId(4242), KinoTatry)
    val urls = new SourceUrlResolution(scala.concurrent.ExecutionContext.parasitic).resolveAll(Seq(ok, fail))
    urls("Multikino Stary Browar") shouldBe "https://www.filmweb.pl/showtimes/Pozna%C5%84/Multikino+Stary+Browar-633"
    urls.keySet should not contain "Kino Tatry"
  }
}
