package clients.bilety24

import models._
import org.scalatest.prop.TableDrivenPropertyChecks
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.Bilety24OrganizerClient

import java.time.LocalDateTime
import services.movies.SingleCountryNormalizer.titleNormalizer

/** Kino Kosmos, Kino Światowid and Kino Elektronik had their per-venue
 *  `*.bilety24.pl` subdomains decommissioned (DNS pointing at a dead host →
 *  red `ConnectException` bars on /uptime). bilety24.pl moved them onto the
 *  main domain at `www.bilety24.pl/kino/organizator/<slug>-<id>`. This replays
 *  each migrated organizer page through the new client and pins a concrete
 *  screening, proving one fetch recovers the full programme off the new URL. */
class Bilety24OrganizerClientSpec
    extends AnyFlatSpec
    with Matchers
    with OptionValues
    with TableDrivenPropertyChecks {

  // (label, fixtureDirectory, organizerUrl, cinema, pinned title substring (lower-cased), pinned showtime)
  private val venues = Table(
    ("label", "dir", "url", "cinema", "title", "when"),
    ("Kino Kosmos", "kino-kosmos", "https://www.bilety24.pl/kino/organizator/kino-kosmos-1501",
      KinoKosmos: Cinema, "dzień objawienia", LocalDateTime.of(2026, 6, 11, 16, 30)),
    ("Kino Światowid", "kino-swiatowid", "https://www.bilety24.pl/kino/organizator/kino-swiatowid-1503",
      KinoSwiatowid, "erupcja", LocalDateTime.of(2026, 6, 10, 16, 15)),
    ("Kino Elektronik", "kino-elektronik", "https://www.bilety24.pl/kino/organizator/kino-elektronik-631",
      KinoElektronik, "kumotry", LocalDateTime.of(2026, 6, 12, 18, 15)),
    ("Kino CK Jędrzejów", "kino-ck", "https://www.bilety24.pl/kino/organizator/centrum-kultury-w-jedrzejowie-1458",
      KinoCK, "toy story 5", LocalDateTime.of(2026, 6, 19, 15, 0)),
    ("Kino Metalowiec Kraśnik", "kino-metalowiec", "https://www.bilety24.pl/kino/organizator/centrum-kultury-i-promocji-w-krasniku-1529",
      KinoMetalowiec, "mandalorian i grogu", LocalDateTime.of(2026, 6, 12, 17, 0)),
    ("Kino Sokolnia Słupca", "kino-sokolnia", "https://www.bilety24.pl/kino/organizator/miejski-dom-kultury-w-slupcy-1423",
      KinoSokolnia, "dzień objawienia", LocalDateTime.of(2026, 6, 12, 19, 0)),
    ("Kino nad Wartą Koło", "kino-nad-warta", "https://www.bilety24.pl/kino/organizator/miejski-dom-kultury-w-kole-1621",
      KinoNadWarta, "lalka", LocalDateTime.of(2026, 10, 15, 18, 0))
  )

  forAll(venues) { (label, directory, url, cinema, titleSub, when) =>
    lazy val movies = new Bilety24OrganizerClient(new FakeHttpFetch(directory), url, cinema, titles = titleNormalizer).fetch()

    it should s"return a non-empty, single-cinema film list — $label" in {
      movies should not be empty
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      all(movies.map(_.showtimes)) should not be empty
    }

    it should s"pin a concrete screening that books on www.bilety24.pl — $label" in {
      val film = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains(titleSub)).value
      val slot = film.showtimes.find(_.dateTime == when).value
      slot.bookingUrl.value should startWith("https://www.bilety24.pl/kino/")
    }
  }

  // ── Deferred per-film detail (DetailEnricher) ──────────────────────────────

  // bilety24 organizer rows carry no film identity beyond the title, so each
  // film's `/kino/<slug>` event page is exposed as `filmUrl` and fetched for its
  // detail. The film facts a venue types there are pinned in
  // Bilety24EventPageCreditsSpec. (Recorded event page:
  // https://www.bilety24.pl/kino/1501-dzien-objawienia-157217?id=935542)
  private val kosmos =
    new Bilety24OrganizerClient(new FakeHttpFetch("kino-kosmos"),
      "https://www.bilety24.pl/kino/organizator/kino-kosmos-1501", KinoKosmos, titles = titleNormalizer)

  it should "expose each film's /kino event page as filmUrl for deferred detail" in {
    val film = kosmos.fetch().find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("dzień objawienia")).value
    film.filmUrl.value shouldBe "https://www.bilety24.pl/kino/1501-dzien-objawienia-157217?id=935542"
  }

  it should "harvest synopsis and poster off the event page" in {
    val ref    = kosmos.fetch().find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("dzień objawienia")).value.filmUrl.value
    val detail = kosmos.fetchFilmDetail(ref).value

    detail.synopsis.value should startWith("Gdybyś dowiedział się, że nie jesteśmy sami")
    detail.synopsis.value should include("Emily Blunt")
    detail.posterUrl.value shouldBe
      "https://image.bilety24.pl/original/dealer-default/1501/dzien-objawienia-emily-digital-1080x1920px.jpg"
    // Kino Kosmos typed no credits into this page, so it states none.
    detail.releaseYear shouldBe None
    detail.director    shouldBe empty
    detail.cast        shouldBe empty
  }

  // Forum Bolesławiec glues the version word to the title with an underscore
  // ("Supergirl_dubbing", "Supergirl_napisy"). Those must un-glue, merge into one
  // film, and surface the version as a Showtime.format badge — otherwise each
  // language variant fragments into its own card with no format info.
  "Bilety24OrganizerClient.parse" should
    "merge underscore-glued format variants into one film and surface the format tokens" in {
    val html =
      """<html><body>
        |<a href="/kino/1-supergirl-10?id=1" title="Film: Supergirl_dubbing - 2026-06-19 18:00 - Bolesławiec">buy</a>
        |<a href="/kino/1-supergirl-11?id=2" title="Film: Supergirl_napisy - 2026-06-20 20:30 - Bolesławiec">buy</a>
        |</body></html>""".stripMargin
    val movies = Bilety24OrganizerClient.parse(html, KinoForumBoleslawiec, titleNormalizer)
    movies.map(_.movie.title) shouldBe Seq("Supergirl")
    movies.head.showtimes.map(_.format).toSet shouldBe Set(List("DUB"), List("NAP"))
  }

  // Forum Bolesławiec also glues a programme-strand marker with an underscore —
  // "Monterey Pop_DKF" (Dyskusyjny Klub Filmowy), "…_FKS". Unlike the format
  // words it carries no version meaning, so it must be stripped (not surfaced as
  // a badge) — otherwise the DKF screening becomes its own "Monterey Pop_DKF"
  // card instead of merging onto the regular "Monterey Pop" run.
  it should "strip a trailing _DKF/_FKS programme tag so the screening merges onto the clean title" in {
    val html =
      """<html><body>
        |<a href="/kino/1-monterey-pop-10?id=1" title="Film: Monterey Pop_DKF - 2026-06-29 19:00 - Bolesławiec">buy</a>
        |<a href="/kino/1-monterey-pop-11?id=2" title="Film: Monterey Pop - 2026-06-30 20:00 - Bolesławiec">buy</a>
        |</body></html>""".stripMargin
    val movies = Bilety24OrganizerClient.parse(html, KinoForumBoleslawiec, titleNormalizer)
    movies.map(_.movie.title) shouldBe Seq("Monterey Pop")
    movies.head.showtimes.map(_.format).toSet shouldBe Set(List.empty[String])
  }

  it should "list each screening once, although the page links it twice (event page + buy button)" in {
    // bilety24 renders every bookable screening as TWO anchors with near-identical
    // titles: the event page `/kino/<id>-<slug>-<eid>` ("Film: X - date time - city")
    // and the buy button `/kup-bilet-na-<id>-<slug>-<eid>` ("Kup bilet - Film: X - …").
    // Both parsed as slots, and the (dateTime, bookingUrl) dedup kept both — prod
    // served every Braniewo/Środa screening twice until 2026-09-23.
    val html = new String(java.nio.file.Files.readAllBytes(java.nio.file.Paths.get(
      "scrapers/src/test/resources/fixtures/roster-audit/bilety24-organiser-477-sroda-wielkopolska.html")),
      java.nio.charset.StandardCharsets.UTF_8)
    html should include("kup-bilet-na-") // the shape under test is really in the fixture
    val movies = Bilety24OrganizerClient.parse(html, KinoForumBoleslawiec, titleNormalizer)

    val EventId  = """[?&]id=(\d+)""".r
    val urls     = movies.flatMap(_.showtimes).map(_.bookingUrl.value)
    val eventIds = urls.map(u => EventId.findFirstMatchIn(u).value.group(1))

    eventIds should not be empty
    eventIds.distinct should have size eventIds.size.toLong // each screening exactly once
    // The event page wins where the page has one; a buy button alone (some screenings
    // are linked only that way) still keeps its screening.
    urls should contain("https://www.bilety24.pl/kino/477-100-dni-misja-zeus-162003?id=987082")
    urls should contain("https://www.bilety24.pl/kup-bilet-na-477-ksiega-pustyni-161744?id=990819")
  }

  // The organizer page's banner strip carries each film's poster under its "Film: <Title>" anchor.
  private lazy val kosmosFilms = kosmos.fetch()

  "Bilety24OrganizerClient" should "take a film's poster from the page's banner under the same title" in {
    kosmosFilms.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("żywot briana")).value.posterUrl.value shouldBe
      "https://image.bilety24.pl/nf_repertoire_cinema_medium/dealer-default/1501/zywot-briana-plakat.png"
    kosmosFilms.count(_.posterUrl.isDefined) should be > kosmosFilms.size / 2
  }

  it should "not take a series graphic the banners give several films as any one's poster" in {
    kosmosFilms.flatMap(_.posterUrl) should not contain
      "https://image.bilety24.pl/nf_repertoire_cinema_medium/dealer-default/1501/facebook-instagram-plakat-publikacja.png"
  }
}
