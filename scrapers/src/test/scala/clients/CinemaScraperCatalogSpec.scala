package clients

import clients.tools.ListedFilms.*
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{ListingFeed, SiteFilmId}
import clients.tools.{FailingHttpFetch, FakeHttpFetch, ScriptedByUrlHttpFetch, WebediaVenues}
import models.FreshnessKind
import models.*
import org.scalatest.{LoneElement, OptionValues}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.{CinemaEgress, CinemaScraperCatalog}
import services.cinemas.de.{GermanFeed, GermanSources}
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.cinemas.common.{CinemaScraper, FlicksClient, FlicksMarket, GatsbyBoxOfficeClient, MultiListingScraper, SecondFeedFacts}
import services.cinemas.pl.*
import services.cinemas.us.{AlamoDrafthouseClient, CinemaPlusClient, MitchellTheatresClient, SquarespaceEventsClient, UsChainVenues}
import services.cinemas.uk.{AdmitOneClient, BridlingtonForumClient, HolyheadCinemaClient, GlitterfishGuideClient, GwynHallClient, JacroSiteClient, LewesDepotClient, TaposProgrammeClient, IndyClient, BfiCinemasClient, CineworldClient, CurzonClient, CinesyncClient, NovaCinemaClient, OmniplexClient, ImcCinemasClient, KinoDigitalClient, QuadDerbyClient, ReelJacroClient, SavoyClient, SpektrixClient, TicketsolveClient, ScottCinemasClient, VeeziSessionsClient, WtwCinemasClient}
import services.cinemas.us.{AmcClient, RegalClient}
import _root_.tools.{CachingDetailFetch, HttpFetch}
import ratchets.testsupport.ThePoint.thePoint
import services.freshness.Freshness

import java.time.{LocalDate, LocalDateTime}
import scala.concurrent.duration.*
import scala.io.Codec
import scala.util.Using
import java.util.concurrent.ForkJoinPool

/**
 * Guards the per-cinema fetch seams the catalog wires for venues whose origin
 * blocks our Fly datacenter IP, so they must fetch through their own injected
 * seam — NOT the shared `http` — or the live scrape regresses:
 *   - biletyna.pl 403s our IP (Cloudflare waiting-room) → Kino Kameralne /
 *     ADA Kino Studyjne fetch through `bnFetch` (the residential proxy in prod, fixture fake here).
 *   - bilety.ck105.koszalin.pl (Kino Kryterium) times out our IP AND every Decodo
 *     proxy IP at the TCP layer → fetches through `zyteFetch` (Zyte's
 *     true-residential network in prod, the one egress that reaches it).
 *   - www.flicks.us 403s our IP behind Cloudflare → every US Flicks venue fetches
 *     through `flicksFetch` (the Decodo residential proxy in prod).
 *   - vwc.odeon.co.uk 403s our IP behind Cloudflare too (since the 2026-08-29 move
 *     to Hetzner changed the egress IP) → all 102 Odeon venues fetch through
 *     `odeonFetch`.
 * Each seam's fixture-less `http` makes a leaked fetch throw / come back empty,
 * so a refactor that re-buries the fetch on `http` is caught here.
 */
class CinemaScraperCatalogSpec extends AnyFlatSpec with Matchers with OptionValues with LoneElement {

  // `http` deliberately points at a fixture directory without any biletyna/ck105
  // capture, so any cinema that wrongly fetches through it (instead of its own
  // seam) fails.
  private val http = new FakeHttpFetch("does-not-exist")

  /** Catalog with each Fly-IP-blocked seam pointed at a fixture directory (or the
   *  fixture-less `http` by default); a cinema that leaks onto the wrong seam
   *  throws / returns empty. */
  private def catalog(biletyna:   String = "does-not-exist",
                      zyte:       String = "does-not-exist",
                      direct:     HttpFetch = http,
                      today:      LocalDate = LocalDate.of(2026, 6, 6),
                      flicks:     HttpFetch = http,
                      vue:        HttpFetch = http,
                      odeon:      HttpFetch = http,
                      odeonToken: Option[String] = None,
                      curzonToken: Option[String] = None): CinemaScraperCatalog =
    CatalogueOver(
      CinemaEgress(direct, multikino = direct, biletyna = new FakeHttpFetch(biletyna), zyte = new FakeHttpFetch(zyte),
        flicks = flicks, vue = vue, vista = odeon, odeonBearer = services.cinemas.uk.VistaBearer.fixed(odeonToken), curzonBearer = services.cinemas.uk.VistaBearer.fixed(curzonToken)),
      today)

  /** The slug of the page a cinema is listed on. */
  private def pageOf(cinema: Cinema): City = City.forCinema(cinema).value
  private def de(slug: String): City = Country.Germany.bySlug(CitySlug(slug))
  private def us(slug: String): City = Country.UnitedStates.bySlug(CitySlug(slug))
  private def pl(slug: String): City = Country.Poland.bySlug(CitySlug(slug))

  /** An HttpFetch that fails every GET and POST with a uniquely-identifiable
   *  message, so a test can prove WHICH seam a scraper egressed through by catching
   *  it (Vue POSTs its token, so POST must be tagged too). */
  private def probe(tag: String): HttpFetch =
    new FailingHttpFetch((method, url) => new RuntimeException(s"SEAM:$tag $method $url"))

  /** The `SEAM:` tag reachable anywhere in a throwable's cause chain. */
  private def seamChain(t: Throwable): String =
    Iterator.iterate(t)(_.getCause).takeWhile(_ != null).flatMap(x => Option(x.getMessage)).mkString(" | ")

  /** A catalog over `egress` on a clock fixed at 2026-06-06, its chains' detail caches built by `chainDetailCache`. */
  private def catalogOver(egress: CinemaEgress,
                          chainDetailCache: (String, HttpFetch, scala.concurrent.duration.FiniteDuration) => HttpFetch = (_, h, ttl) => new CachingDetailFetch(h, ttl, maintenance = ForkJoinPool.commonPool())) =
    new CinemaScraperCatalog(egress, venueClock = models.VenueClock.fixedOn(LocalDate.of(2026, 6, 6)),
      chainDetailCache = chainDetailCache, titles = titleNormalizer,
      lastListing = _ => scala.util.Success(Nil), backgroundLoads = CinemaScraperCatalog.OnTheAskingThread)

  /** A catalog whose Flicks egress answers every URL with an empty page and records it: the requests made, and the catalog. */
  private def catalogWithRecordedFlicksEgress(): (scala.collection.mutable.Buffer[String], CinemaScraperCatalog) = {
    val egressReads = scala.collection.mutable.Buffer.empty[String]
    val egress      = new clients.tools.ScriptedByUrlHttpFetch(url => { egressReads += url; "<html></html>" })
    (egressReads, catalogOver(CinemaEgress.direct(http).copy(flicks = egress)))
  }

  "CinemaScraperCatalog" should "route Kino Kameralne through the injected biletyna seam, not the shared http" in {
    val scraper = catalog(biletyna = "kino-kameralne").all.find(_.cinema == KinoKameralne).value
    val movies  = scraper.fetch()  // reads the kino-kameralne fixture via bnFetch
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoKameralne)
  }

  // kinomalta.pl answers an address it distrusts with a 200 decoy (generated filler articles, `<!-- efeb-articles -->`, no
  // ScreeningEvent). Which address that is moves: the worker's own on 2026-12-11, while the proxy read the repertoire; on
  // 2026-12-15 the worker's host read all 64 screenings, while every scrape through the proxy had come back empty since
  // 2026-12-12. So the venue is read directly, then through the proxy when that page lists nothing.
  private def maltaOver(direct: HttpFetch, proxy: HttpFetch) =
    catalogOver(CinemaEgress.direct(direct).copy(biletyna = proxy)).all.find(_.cinema == CharlieMonroe).value.fetch()

  it should "read Kino Malta Charlie Monroe directly, never asking the proxy while the page lists screenings" in {
    maltaOver(direct = new FakeHttpFetch("charlie-monroe"), proxy = probe("PROXY")).flatMap(_.showtimes) should not be empty
  }

  it should "read Kino Malta Charlie Monroe through the residential proxy when the direct page is a decoy" in {
    val decoy = new clients.tools.ScriptedByUrlHttpFetch(_ => "<html><!-- efeb-articles --></html>")
    maltaOver(direct = decoy, proxy = new FakeHttpFetch("charlie-monroe")).flatMap(_.showtimes) should not be empty
  }

  it should "route ADA Kino Studyjne through the injected biletyna seam, not the shared http" in {
    val scraper = catalog(biletyna = "ada-kino-studyjne").all.find(_.cinema == AdaKinoStudyjne).value
    val movies  = scraper.fetch()  // reads the ada-kino-studyjne fixture via bnFetch
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(AdaKinoStudyjne)
  }

  // kinomarzenie.pl's LiteSpeed answers a browser User-Agent from the worker's Hetzner IP with a reCAPTCHA page
  // (every page: /repertuar, the day partials, the film pages) and has since 2026-09-30, while every Decodo IP gets the
  // programme — so Kino Marzenie egresses through the residential seam. Fixtures captured 2026-10-12: /repertuar and
  // its first week of day partials, LALKA on the 12th at 16:00 and 19:15.
  it should "route Kino Marzenie through the residential seam, not the shared http" in {
    val scraper = catalog(biletyna = "kino-marzenie-2026-10-12", today = LocalDate.of(2026, 10, 12)).all.find(_.cinema == KinoMarzenie).value
    val chunked = scraper match {
      case c: services.cinemas.common.ChunkedCinemaScraper => c
      case other => fail(s"Kino Marzenie is scraped by ${other.getClass.getSimpleName}, not a chunked scraper")
    }
    val movies  = chunked.fetchChunk(chunked.planChunks().head)
    movies.find(_.movie.title == "LALKA").value.showtimes.map(_.dateTime) should contain allOf (
      LocalDateTime.of(2026, 10, 12, 16, 0),
      LocalDateTime.of(2026, 10, 12, 19, 15))
  }

  // Kino Śnieżka (Dębica) moved its box office off MSI (bilety.mokdebica.pl now
  // serves empty month pages, white since 2026-09-27) onto the venue's own
  // bilety24 subdomain, which mokdebica.pl links as "Repertuar kina". Fixtures
  // captured live 2026-09-29: the repertoire and its 25 event pages, 13 of them
  // films; the concerts and plays carry no "Film:" buy buttons and stay out.
  it should "route Kino Śnieżka through mokdebica.bilety24.pl, not its dead MSI instance" in {
    val movies = catalog(direct = new FakeHttpFetch("kino-sniezka-debica")).all.find(_.cinema == KinoSniezka).value.fetch()
    movies.map(_.cinema).toSet shouldBe Set(KinoSniezka)
    movies.size shouldBe 13
    movies.find(_.movie.title == "Lalka").value.showtimes.map(_.dateTime) should contain(
      java.time.LocalDateTime.of(2026, 10, 2, 18, 45))
  }

  // Both Skierniewice venues sell every ticket through biletyna, one place page
  // each: Kinoteatr Polonez (the cinema, two halls) and the CKiS concert hall
  // at ul. Reymonta 33, which screens the odd film between concerts. Filmweb
  // (320 / 3149) had gone empty for both — CKiS white from 2026-09-22, Polonez
  // kept "green" on one stray slot against 50 real screenings. Fixtures
  // captured live 2026-09-26.
  it should "route Kino Polonez through its biletyna place page, not Filmweb" in {
    val movies = catalog(biletyna = "biletyna-skierniewice").all.find(_.cinema == KinoPolonez).value.fetch()
    movies.map(_.cinema).toSet shouldBe Set(KinoPolonez)
    val slot = movies.find(_.movie.title == "Mistyczka").value.showtimes
      .find(_.dateTime == java.time.LocalDateTime.of(2026, 9, 26, 18, 15)).value
    slot.bookingUrl.value shouldBe "https://biletyna.pl/film/Mistyczka?eid=704171#opis"
  }

  it should "route Kino CKiS Skierniewice through its biletyna concert-hall page, keeping only the films" in {
    val movies = catalog(biletyna = "biletyna-skierniewice").all.find(_.cinema == KinoCKiSSkierniewice).value.fetch()
    movies.map(_.cinema).toSet shouldBe Set(KinoCKiSSkierniewice)
    val slot = movies.find(_.movie.title == "Krajobraz po bitwie").value.showtimes
      .find(_.dateTime == java.time.LocalDateTime.of(2026, 9, 29, 19, 0)).value
    slot.bookingUrl.value shouldBe "https://biletyna.pl/film/Krajobraz-po-bitwie-1970?eid=694150#opis"
    movies.size should be <= 9   // the page's 9 ScreeningEvents; its 19 concerts/plays stay out
  }

  // Six biletyna-ticketed venues whose Filmweb listing had fallen out of step
  // with the box office: green on one or two stray slots while biletyna sold
  // their real week (the `thin` uptime flag found them, 2026-09-26). Each now
  // reads its own biletyna place page. Street addresses were matched against
  // Filmweb's /info for each. Fixtures captured live 2026-09-26.
  private val desyncedFilmwebVenues = Seq(
    (KinoGiewont, "resident evil", java.time.LocalDateTime.of(2026, 9, 29, 19, 50),
      "https://biletyna.pl/film/Resident-Evil?eid=704440#opis"),
    (KinoKulturaWolomin, "folwark zwierzęcy", java.time.LocalDateTime.of(2026, 9, 29, 15, 0),
      "https://biletyna.pl/film/Folwark-zwierzecy?eid=704317#opis"),
    (KinoCentrumWadowice, "lalka", java.time.LocalDateTime.of(2026, 10, 4, 19, 0),
      "https://biletyna.pl/film/Lalka-2026?eid=695958#opis"),
    (KinoLen, "lalka", java.time.LocalDateTime.of(2026, 10, 6, 17, 0),
      "https://biletyna.pl/film/Lalka-2026?eid=699411#opis"),
    (KinoApolloDzialdowo, "tedi i magiczna lampa", java.time.LocalDateTime.of(2026, 10, 1, 16, 0),
      "https://biletyna.pl/film/Tedi-i-magiczna-lampa?eid=702412#opis"),
    (KinoZaRogiemChmielno, "wojna z dziadkiem", java.time.LocalDateTime.of(2026, 9, 30, 13, 0),
      "https://biletyna.pl/film/Wojna-z-dziadkiem?eid=699434#opis"),
    // Grójec (Filmweb 1683) read white from 2026-10-28: Filmweb carried one
    // 11-07 slot, past its 7-day window, while biletyna sold 26 screenings from
    // 11-04. Captured live 2026-10-30.
    (KinoGrojeckiOsrodekKultury, "zapomniana wyspa", java.time.LocalDateTime.of(2026, 11, 4, 17, 0),
      "https://biletyna.pl/film/Zapomniana-wyspa?eid=717422#opis"),
  )
  for (cinema, title, when, booking) <- desyncedFilmwebVenues do
    it should s"route ${cinema.displayName} through its biletyna place page, not Filmweb" in {
      val movies = catalog(biletyna = "biletyna-filmweb-desynced").all.find(_.cinema == cinema).value.fetch()
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      val film = movies.titledLike(title)
      film.showtimes.find(_.dateTime == when).value.bookingUrl.value shouldBe booking
    }

  // Two venues Filmweb (3137 / 1532) had gone empty for by 2026-09-27 — three
  // straight empty scrapes — while each kept selling its film nights on
  // biletyna. CKiS Pruszków's page is past the place page's 50-event cap, so
  // its later screenings come off the paginated feed; Grajewo's page mixes the
  // films with concerts and plays that must stay out. Fixtures captured live
  // 2026-09-27.
  private val emptyFilmwebVenues = Seq(
    (KinoCKiSPruszkow, "Lalka (2026)", java.time.LocalDateTime.of(2026, 10, 30, 19, 0),
      "https://biletyna.pl/film/Lalka-2026?eid=707060#opis"),
    (KinoDomKulturyGrajewo, "Niebo nad Normandią", java.time.LocalDateTime.of(2026, 10, 11, 19, 0),
      "https://biletyna.pl/film/Niebo-nad-Normandia?eid=706160#opis"),
  )
  for (cinema, title, when, booking) <- emptyFilmwebVenues do
    it should s"route ${cinema.displayName} through its biletyna place page, not an empty Filmweb" in {
      val movies = catalog(biletyna = "biletyna-filmweb-empty").all.find(_.cinema == cinema).value.fetch()
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      movies.find(_.movie.title == title).value.showtimes
        .find(_.dateTime == when).value.bookingUrl.value shouldBe booking
      all (movies.flatMap(_.showtimes).flatMap(_.bookingUrl)) should not include "/koncert/"
    }

  // Kino Słońce (Wieruszów) read white from 2026-10-29 on Filmweb 2334, which
  // listed nothing for the next 12 days, while its own MSI portal sold screenings
  // from 11-06. Captured live 2026-10-30.
  it should "scrape Kino Słońce off its own MSI portal, not Filmweb" in {
    val fixtures = new FakeHttpFetch("msi-kino-slonce")
    val movies = catalog(direct = fixtures, today = LocalDate.of(2026, 10, 30)).all.find(_.cinema == KinoSlonce).value.fetch()
    movies.map(_.cinema).toSet shouldBe Set(KinoSlonce)
    movies.titledLike("baranek shaun")
      .showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 11, 6, 16, 0))
  }

  // The Filmweb-only venues moved onto their own box offices on 2026-09-27 —
  // biletyna, MSI, systembiletowy, ekobilet and NoveKino — each of which listed
  // more (in total about three times the showtimes) than Filmweb did. Fixtures
  // captured live that day through this catalog; the counts pin that capture, so
  // a venue wired back onto Filmweb, or onto the wrong page, reads nothing.
  private val switchedOffFilmweb: Map[Cinema, (Int, Int)] = Map(
    GoKinoOlawa -> (13, 126),
    KinoCKiF -> (17, 67),
    KinoChDK -> (18, 78),
    KinoCinemaLumiereSuwalki -> (12, 67),
    KinoCinemaN -> (8, 45),
    KinoDobrychFilmow -> (11, 81),
    KinoECK -> (18, 56),
    KinoFenix -> (8, 47),
    KinoGornikLeczyca -> (16, 124),
    KinoGrazyna -> (6, 52),
    KinoGryf -> (2, 10),
    KinoJDK -> (13, 73),
    KinoKongres -> (3, 31),
    KinoKosmosMlawa -> (5, 25),
    KinoMOKPolice -> (6, 7),
    KinoMazur -> (4, 6),
    KinoMiGOK -> (10, 53),
    KinoMiejsce -> (7, 31),
    KinoMorskieOko -> (16, 74),
    KinoMuzaMyslenice -> (9, 41),
    KinoMuzaWloszczowa -> (16, 108),
    KinoOOK -> (7, 25),
    KinoOaza -> (15, 43),
    KinoOstrovia -> (13, 96),
    KinoPokoj -> (9, 39),
    KinoRadosc -> (8, 23),   // its concerts and play (ticketed "bilety-na-koncert/spektakl") dropped
    KinoRelaks -> (13, 40),
    KinoRenesans -> (5, 38),
    KinoRodlo -> (13, 41),
    KinoPromienRawicz -> (10, 49),   // Rawicz: its own repertoire is prose; biletyna sells the lot
    KinoSlawa -> (18, 67),   // Międzyrzec's one screen, once (Filmweb listed it twice, as 1658 and 1850)
    KinoSokolZakopane -> (8, 41),
    KinoStarowka -> (11, 53),
    KinoSybilla -> (6, 30),
    KinoTeatrSieradz -> (16, 168),
    KinoUciecha -> (13, 46),
    KinoUciechaCzluchow -> (15, 48),
    KinoWKadrze -> (6, 6),
    KinoWielickaMediateka -> (10, 25),
    KinoWilga -> (13, 94),
    KinoZbyszekOlkusz -> (12, 69),
    KinoZdrojBusko -> (8, 19),
    KinoZodiak -> (2, 16),
    KinoteatrPasja -> (15, 64),
    NoveKinoSiedlce -> (26, 242),
  )
  private lazy val switchedCatalog = {
    val fixtures = new FakeHttpFetch("filmweb-only-switch")
    catalog(biletyna = "filmweb-only-switch", direct = fixtures, today = LocalDate.of(2026, 9, 27))
  }
  for (cinema, (films, showtimes)) <- switchedOffFilmweb do
    it should s"scrape ${cinema.displayName} off its own box office, not Filmweb" in {
      val movies = switchedCatalog.all.find(_.cinema == cinema).value.fetch()
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      (movies.size, movies.map(_.showtimes.size).sum) shouldBe ((films, showtimes))
    }

  // The Filmweb-only venues whose own sites needed a scraper of their own
  // (2026-09-27): each is wired to it, so none is left reading Filmweb.
  private val ownSiteScrapers: Seq[(Cinema, Class[? <: CinemaScraper])] = Seq(
    KinoCKZambrow          -> classOf[ModernEventsCalendarClient],
    KinoSokolNisko         -> classOf[ModernEventsCalendarClient],
    KinoKulturaBelchatow   -> classOf[IksorisBookingClient],
    KinoSokolniaKepno      -> classOf[IksorisRepertoireClient],
    KinoPlon               -> classOf[IksorisRepertoireClient],
    KinoGwiazdaKetrzyn     -> classOf[KinoGwiazdaKetrzynClient],
    KinoIskra              -> classOf[KinoIskraClient],
    KinoLukow              -> classOf[KinoLukowClient],
    KinoWars               -> classOf[KinoWarsClient],
    KinoStylowy            -> classOf[KinoStylowyClient],
    KinoTomi               -> classOf[KinoTomiClient],
    KinoRomaRawa           -> classOf[KinoRomaRawaClient],
    KinoBajkaBlonie        -> classOf[KinoBajkaBlonieClient],
    KinoMetalowiecNowaDeba -> classOf[KinoMetalowiecNowaDebaClient],
    KinoEva                -> classOf[KinoEvaClient],
    KinoBCK                -> classOf[IksorisBookingClient],
    KinoRemus              -> classOf[KinoRemusClient],
    KinoWCK                -> classOf[IksorisCalendarClient],
  )
  for (cinema, scraper) <- ownSiteScrapers do
    it should s"scrape ${cinema.displayName} off its own site with ${scraper.getSimpleName}" in {
      catalog().all.find(_.cinema == cinema).value.getClass shouldBe scraper
    }

  // Kino Teatr Sieradz's MSI portal stamps "FILM: " on its film rows only, so
  // "Film: lalka" reached TMDB with the label on. The label is stripped where
  // present; the unlabelled rows stay — a classic ("KLASYKA KINA: ORLANDO") and
  // a broadcast (André Rieu) are screenings too, so the label can't be a filter
  // (the live page, 2026-09-27, listed both beside the labelled films).
  it should "strip Kino Teatr Sieradz's FILM: label, keeping its unlabelled screenings" in {
    val titles = switchedCatalog.all.find(_.cinema == KinoTeatrSieradz).value.fetch().map(_.movie.title)
    titles should contain allOf ("Lalka", "Dzień dziecka ks. jana kaczkowskiego", "Vincent. Legenda oceanu",
      "Totalna magia 2", "Klasyka kina: orlando",
      // a comma no version tag precedes is the title's own (MSI's Łęczyca distributor strip must leave it)
      "Powiedz mi, co czujesz", "Czas, który nie nadszedł")
    titles.exists(_.toLowerCase(java.util.Locale.ROOT).contains("rieu")) shouldBe true
    all (titles.map(_.toLowerCase(java.util.Locale.ROOT))) should not startWith "film:"
  }

  it should "keep Sucha Beskidzka's systembiletowy feed to its cinema, not the cabaret and musicals it also sells" in {
    val titles = switchedCatalog.all.find(_.cinema == KinoCKiF).value.fetch().map(_.movie.title.toLowerCase(java.util.Locale.ROOT))
    titles should not be empty
    all (titles) should (not include "kabaret" and not include "musical")
  }

  // Kino Fenomen (WDK) is iframe639.biletyna.pl — a biletyna host whose per-film
  // /artist/view/id detail pages 403 our Fly IP behind Cloudflare, so its deferred
  // detail enrichment must fetch through `bnFetch`, not the shared `http`. Wired
  // on `http` (as it was when the venue was added), every detail fetch 403s → the
  // enrichment /uptime bar goes red; here the fixture-less `http` makes the leak a
  // hard failure. Fixture captured 2026-07-04 from `iframe639.biletyna.pl/?display=events`.
  it should "route Kino Fenomen through the injected biletyna seam, not the shared http" in {
    val scraper = catalog(biletyna = "kino-fenomen").all.find(_.cinema == KinoFenomen).value
    val movies  = scraper.fetch()  // reads the kino-fenomen fixture via bnFetch
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoFenomen)
  }

  // Kino Kryterium's origin (bilety.ck105.koszalin.pl) silently times out our Fly
  // egress IP AND every Decodo proxy IP at the TCP layer, so a direct scrape came
  // back empty → a permanent white /uptime bar. It must fetch through the Zyte
  // seam (the one egress that reaches it). The shared `http` has no ck105 fixture,
  // so a fetch that leaked onto it returns empty and this fails. Fixture captured
  // 2026-06-15 from the live month pages `/MSI/mvc/pl?sort=Name&date=2026-06` (+ 2026-07).
  it should "route Kino Kryterium through the injected Zyte seam, not the shared http" in {
    val scraper = catalog(zyte = "kino-kryterium").all.find(_.cinema == KinoKryterium).value
    val movies  = scraper.fetch()  // reads the kino-kryterium fixture via zyteFetch
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoKryterium)
  }

  // flicks.co.uk is RETIRED as a UK source (the owner, 2026-12-03, Record scrape fixtures #226/#227: "retire flicks
  // but keep the cinemas data"): from 2026-12-02 it 403'd every page, directly and through the residential proxy. A
  // venue it alone sourced (Abbeygate Bury St Edmunds, a flicks-primary independent) stays wired, awaiting a source:
  // its scrape fails at once asking nothing, and the worker never schedules it, while its films' pages are still read
  // for the listings it holds. No own-site UK venue falls back to Flicks.
  it should "keep every Flicks-only UK venue wired but unscraped, awaiting its own source" in {
    val asked = new java.util.concurrent.atomic.AtomicInteger
    val c = catalog(flicks = new ScriptedByUrlHttpFetch(_ => { asked.incrementAndGet(); "<html></html>" }))
    val arc = c.all.find(_.cinema == UkRoster("AbbeygateBuryStEdmunds")).value
    arc.awaitingSource shouldBe true
    the [services.cinemas.common.SourceRetired] thrownBy arc.fetch() should have message
      "flicks.co.uk retired: it has answered 403 to every route since 2026-12-02 (the owner retired it, 2026-12-03); awaiting this venue's own-site scraper"
    asked.get shouldBe 0
    arc.filmPageReader shouldBe defined
    val retired = c.all.filter(_.awaitingSource)
    retired should have size 56
    retired.foreach(_.listingFeed shouldBe ListingFeed.OwnSource)
    c.all.filterNot(_.awaitingSource).flatMap(_.scrapeHosts) should not contain FlicksMarket.UnitedKingdom.host
    c.flicksFallbackSlugs.values.map(_.market).toSet shouldBe Set(FlicksMarket.UnitedStates)
  }

  // THE LIST of unscraped venues (`models.UnscrapedVenues`, every country) is the catalog's own answer, written down: users'
  // lists drop an unscraped venue once its showtimes pass (`models.ListedVenues`), so the venue must stay recorded
  // somewhere. A venue that gets a scraper, or loses its source, fails this until the file holds the rows the failure prints.
  it should "hold the checked list of unscraped venues equal to the venues awaiting a source" in {
    val rows = catalog().all.filter(_.awaitingSource).map { scraper =>
      val retirement = scraper match {
        case retired: services.cinemas.common.RetiredSourceScraper => retired.retirement
        case other => fail(s"${other.cinema.displayName} awaits a source but is no RetiredSourceScraper: say why and since when")
      }
      val country = City.forCinema(scraper.cinema).value.country.code
      Seq(country, scraper.cinema.displayName, retirement.source, retirement.since.toString, retirement.why).mkString("\t")
    }.sorted
    val checked = UnscrapedVenues.all.map(v => Seq(v.country, v.venue, v.source, v.since.toString, v.why).mkString("\t")).sorted
    withClue("the rows of common/src/main/resources/unscraped-venues.tsv should be:\n" + rows.mkString("\n") + "\n")(checked shouldBe rows)
  }

  // The Leatherhead, Tivoli Wimborne, Whitby Pavilion, UPP Oxford, Northampton Filmhouse and Gulbenkian left flicks.co.uk for their own sites (2026-12-06).
  it should "scrape six venues that left the retired flicks.co.uk from their own sites" in {
    val c = catalog(flicks = new ScriptedByUrlHttpFetch(_ => "<html></html>"))
    def scraper(venue: String) = c.all.find(_.cinema == UkRoster(venue)).value
    Seq("LeatherheadTheatreCinemaLeatherhead", "TivoliTheatreWimborne", "PavilionCinemaWhitby", "UltimatePicturePalaceOxford", "NorthamptonFilmhouse", "GulbenkianTheatre")
      .foreach(venue => scraper(venue).awaitingSource shouldBe false)
    scraper("TivoliTheatreWimborne") shouldBe a [services.cinemas.uk.TivoliWimborneClient]
    scraper("UltimatePicturePalaceOxford") shouldBe a [services.cinemas.uk.UltimatePicturePalaceClient]
    scraper("GulbenkianTheatre") shouldBe a [services.cinemas.uk.GulbenkianClient]
  }

  // Three more are halls on their own Wix sites, each read off its home or events page (`wixcinema` specs): Kino-Teatr's day-to-day
  // page, Chiddingfold's film cards with their event pages, and the New Vic Tisbury's events list. The Royal Cinema Faversham, also a
  // Wix site, keeps its programme in a Wix Data collection loaded by script and stays awaiting a source.
  it should "read Kino-Teatr, Chiddingfold and the New Vic Tisbury off their own Wix sites, and keep the Royal Faversham awaiting a source" in {
    val all = catalog().all
    Seq("KinoTeatr", "ChiddingfoldVillageHallCinema", "TheNewVicTisburyVillageHall").foreach { name =>
      all.find(_.cinema == UkRoster(name)).value.awaitingSource shouldBe false
    }
    all.find(_.cinema == UkRoster("KinoTeatr")).value.scrapeHosts shouldBe Set("www.kino-teatr.co.uk")
    all.find(_.cinema == UkRoster("ChiddingfoldVillageHallCinema")).value.scrapeHosts shouldBe Set("www.chiddingfoldcinema.com")
    all.find(_.cinema == UkRoster("TheNewVicTisburyVillageHall")).value.scrapeHosts shouldBe Set("www.newvictisbury.com")
    all.find(_.cinema == UkRoster("RoyalCinemaFaversham")).value.awaitingSource shouldBe true
  }

  // Three more share one CinemaCloud cinema-site template (`cinemacloud` spec): Olympic Barnes, the Power Station and Selfridges, each on its own host.
  it should "read Olympic Barnes, the Power Station and Selfridges off their own CinemaCloud sites" in {
    val all = catalog().all
    Seq("OlympicCinemaBarnes" -> "www.olympiccinema.com", "TheCinemaInThePowerStation" -> "www.thecinemainthepowerstation.com", "TheCinemaAtSelfridges" -> "www.thecinemaatselfridges.com").foreach { case (name, host) =>
      val scraper = all.find(_.cinema == UkRoster(name)).value
      scraper.awaitingSource shouldBe false
      scraper.scrapeHosts shouldBe Set(host)
    }
  }

  // Four more moved off flicks.co.uk onto their own pages: the IMAX Glasgow's and the Hailsham Pavilion's Ticket Tailor, the Fraser Centre's and the Regent's own pages.
  it should "read the IMAX Glasgow, Hailsham Pavilion, Fraser Centre and Regent Blackpool off their own pages" in {
    val all = catalog().all
    Seq("IMAXAtGlasgowScienceCentre" -> Set("www.tickettailor.com"), "PavilionHailsham" -> Set("hailshampavilion.co.uk", "www.tickettailor.com"),
        "TheFraserCentreTranent" -> Set("www.thefrasercentre.com"), "RegentBlackpool" -> Set("theregentblackpool.co.uk")).foreach { case (name, hosts) =>
      val scraper = all.find(_.cinema == UkRoster(name)).value
      scraper.awaitingSource shouldBe false
      scraper.scrapeHosts shouldBe hosts
    }
  }

  // Nine more moved off flicks.co.uk onto their own pages (each client's spec replays its capture).
  it should "read nine more venues off their own pages" in {
    val all = catalog().all
    Seq("RoyaltyBownessOnWindemere" -> Set("www.theroyaltybowness.co.uk"), "TheAvenueCinemaBelfast" -> Set("www.theavenuecinema.com"),
        "BroadwayLetchworth" -> Set("www.broadway-letchworth.com"), "MarketHallCinemaBrynmawr" -> Set("markethallcinema.co.uk"),
        "VillagePictureHouseCuddington" -> Set("cuddingtonvillage.com"), "PhoenixKirkwallOkneyIslands" -> Set("www.pickaquoy.co.uk"),
        "AnLanntairArtsCentreStornowayIsleOfLewis" -> Set("lanntair.com"), "FestivalDraytonCentre" -> Set("www.festivaldraytoncentre.com"),
        "RedCarpetBartonMarina" -> Set("redcarpetcinema.co.uk")).foreach { case (name, hosts) =>
      val scraper = all.find(_.cinema == UkRoster(name)).value
      scraper.awaitingSource shouldBe false
      scraper.scrapeHosts shouldBe hosts
    }
  }

  // Two more moved off flicks.co.uk: the Cross Hands Hall's Squarespace shop and Mareel's Monad box office.
  it should "read the Cross Hands Hall and Mareel Lerwick off their own sites" in {
    val all = catalog().all
    Seq("CrossHandsHallCinema" -> Set("crosshandshallandcinema.co.uk"), "MareelLerwickShetlandIslands" -> Set("tickets.shetlandarts.org")).foreach { case (name, hosts) =>
      val scraper = all.find(_.cinema == UkRoster(name)).value
      scraper.awaitingSource shouldBe false
      scraper.scrapeHosts shouldBe hosts
    }
  }

  // Haslemere Hall moved to its Monad box office, the platform Mareel reads too (one client, a film category's path each).
  it should "read Haslemere Hall off its Monad box office" in {
    val scraper = catalog().all.find(_.cinema == UkRoster("HaslemereHallCinema")).value
    scraper.awaitingSource shouldBe false
    scraper.scrapeHosts shouldBe Set("www.haslemerehall.co.uk")
  }

  // Three more moved off flicks.co.uk: the King's Lynn Corn Exchange's own site, Tower Mill's Digitickets portal and Beau Sejour's Stellar3 box office.
  it should "read the Corn Exchange King's Lynn, Tower Mill and Beau Sejour off their own sources" in {
    val all = catalog().all
    Seq("CornExchangeCinemaKingSLynn" -> Set("kingslynncornexchange.co.uk"), "TowerMillHeartOfHawick" -> Set("liveborders.digitickets.co.uk"),
        "BeauSejourLeisureCentreGuernsey" -> Set("sogscuba.gov.gg")).foreach { case (name, hosts) =>
      val scraper = all.find(_.cinema == UkRoster(name)).value
      scraper.awaitingSource shouldBe false
      scraper.scrapeHosts shouldBe hosts
    }
  }

  // Fourteen of those venues are Curzon's, read off its Vista ocapi (`CurzonClientSpec`): Curzon Chelsea has no venue
  // here, and Clevedon has no site in Curzon's own roster (Sea Containers sells through Veezi's sessions pages).
  it should "read the Curzon venues off Curzon's Vista ocapi, as a chain no longer awaiting a source" in {
    val curzon = catalog().all.collect { case client: CurzonClient => client }
    curzon should have size 14
    curzon.foreach(_.awaitingSource shouldBe false)
    curzon.foreach(_.listingFeed shouldBe ListingFeed.Chain)
    curzon.flatMap(_.scrapeHosts).toSet shouldBe Set("digital-api.curzon.com")
    curzon.map(_.siteId).distinct should have size 14
    val unmatched = Seq("CurzonCinemaClevedon").map(name => catalog().all.find(_.cinema == UkRoster(name)).value)
    unmatched.foreach(_.awaitingSource shouldBe true)
  }

  // Seventeen of those venues run on the Glitterfish cinema-site platform and read their own site: The Light Cinemas
  // (`<town>.thelight.co.uk`) and Parkway Cinemas (`<town>.parkwaycinemas.co.uk`), each one miniguide script for the
  // whole programme (`GlitterfishGuideClientSpec`).
  it should "read the Light and Parkway venues off their own miniguide scripts, no longer awaiting a source" in {
    val guides = catalog().all.collect { case client: GlitterfishGuideClient => client }
    guides should have size 17
    guides.foreach(_.awaitingSource shouldBe false)
    guides.map(_.guideUrl).distinct should have size 17
    guides.flatMap(_.scrapeHosts).toSet shouldBe
      Seq("walsall", "cambridge", "wisbech", "sittingbourne", "addlestone", "sheffield", "thetford", "bolton", "stockport",
        "bradford", "newbrighton", "banbury", "redhill").map(_ + ".thelight.co.uk").toSet ++
      Seq("louth", "cleethorpes", "workington", "beverley").map(_ + ".parkwaycinemas.co.uk")
    guides.find(_.cinema == UkRoster("ParkwayCinemaLouth")).value.guideUrl shouldBe
      "https://louth.parkwaycinemas.co.uk/resource/services/miniguide/data.ashx"
  }

  // Sixty of those venues run on the Admit One booking platform and read their own site: Arc Cinemas
  // (`<town>.arccinema.co.uk`), Parkway Barnsley (`barnsley.parkwaycinemas.co.uk`), Merlin Cinemas (`<town>.merlincinemas.co.uk`, 14 more of them
  // now), Picturedrome Cinemas (`<town>.picturedromecinemas.co.uk/whatson`), the Living Room cinemas, the Rex Wareham, eight independents' own sites (`/whatson/all`) and Movie House
  // (`moviehouse.co.uk/<town>/whatson`), Picturedrome Cinemas (`<town>.picturedromecinemas.co.uk/whatson`), the Living Room cinemas, the Rex Wareham
  // and eight independents' own sites (`/whatson/all`), each one page for the whole programme (`AdmitOneClientSpec`), and three Reel
  // Cinemas (`<town>.reelcinemas.co.uk`), each its window, advance-bookings and event pages (`ReelClientSpec`).
  it should "read the Arc, Parkway Barnsley, Merlin, Picturedrome, Movie House and Reel venues off their own Admit One pages, no longer awaiting a source" in {
    val admitOne = catalog().all.collect { case client: AdmitOneClient => client }
    admitOne should have size 60
    admitOne.foreach(_.awaitingSource shouldBe false)
    admitOne.map(_.url).distinct should have size 60
    admitOne.flatMap(_.scrapeHosts).toSet shouldBe Set("moviehouse.co.uk", "barnsley.parkwaycinemas.co.uk") ++
      Seq("hull", "morecambe", "quinton").map(_ + ".reelcinemas.co.uk") ++
      Seq("rotherham", "greatyarmouth", "blackpool", "preston", "daventry", "hucknall", "beeston", "peterhead").map(_ + ".arccinema.co.uk") ++
      Seq("prestatyn", "wellington", "thurso", "bodmin", "redruth", "penzance", "coleford").map(_ + ".merlincinemas.co.uk") ++
      Seq("torquay", "redcar", "rhyl", "cromer", "tiverton", "helston", "ilfracombe", "wsm", "ayr", "falmouth", "kingsbridge", "okehampton", "st-ives", "galashiels").map(_ + ".merlincinemas.co.uk") ++
      Seq("westgate-on-sea", "blackwood", "dorchester", "bognor-regis", "wisbech", "clacton-on-sea").map(_ + ".picturedromecinemas.co.uk") ++
      Set("www.thelivingroomcinema.co.uk", "thelivingroomcinemachippy.co.uk", "www.therex.co.uk") ++
      Set("www.theislandcinema.com", "www.domecinema.co.uk", "www.forestcinema.co.uk", "www.genesiscinema.co.uk", "www.lockworkscinema.co.uk",
        "www.majestic-cinema.co.uk", "www.royalcinemas.co.uk", "www.wellingtonorbit.co.uk") ++
      Set("penistoneparamount.co.uk", "stationcinema.com", "wottoncinema.com", "mallardcinema.admit-one.co.uk", "oriondereham.co.uk", "orioncinema.com")
    admitOne.find(_.cinema == UkRoster("MovieHouseCitySideBelfast")).value.url shouldBe "https://moviehouse.co.uk/cityside-belfast/whatson"
  }

  // Thirteen of those venues are Reel Cinemas' Jacro sites (`reelcinemas.co.uk/<town>/`) and read their own site: what's on,
  // coming soon and the film pages (`ReelClientSpec`).
  it should "read the Reel Jacro venues off their own site, no longer awaiting a source" in {
    val reel = catalog().all.collect { case client: ReelJacroClient => client }
    reel should have size 13
    reel.foreach(_.awaitingSource shouldBe false)
    reel.flatMap(_.sourceUrl).distinct should have size 13
    reel.flatMap(_.scrapeHosts).toSet shouldBe Set("reelcinemas.co.uk")
    reel.find(_.cinema == UkRoster("ReelCinemaChippenhamAstoria")).value.sourceUrl.value shouldBe "https://reelcinemas.co.uk/chippenham/"
  }

  // Twenty-one of those venues run on the Indy Systems booking platform and read its API for their site id: two requests a
  // venue, its days and all their showings (`IndyClientSpec`).
  it should "read the Indy Systems venues off the platform's API, no longer awaiting a source" in {
    val indy = catalog().all.collect { case client: IndyClient => client }
    indy should have size 29
    indy.foreach(_.awaitingSource shouldBe false)
    indy.flatMap(_.sourceUrl).distinct should have size 29
    indy.flatMap(_.scrapeHosts).toSet should contain ("api-uk.indy.systems")
    indy.flatMap(_.scrapeHosts).toSet - "api-uk.indy.systems" should have size 29
    indy.find(_.cinema == UkRoster("JamJarCinema")).value.sourceUrl.value shouldBe "https://www.jamjarcinema.com/"
  }

  // Single venues read off their own sites, each by a client of its own (their `*ClientSpec`s), no longer awaiting a source.
  it should "read the own-site venues off their sites" in {
    val ownSites = Seq(
      (UkRoster("ArtsCentreStamford"), "StamfordArtsClient", "www.stamfordartscentre.com"),
      (UkRoster("CapitolHorsham"), "CapitolHorshamClient", "www.thecapitolhorsham.com"),
      (UkRoster("SaffronScreen"), "SaffronScreenClient", "saffronscreen.com"),
      (UkRoster("SidcupStoryteller"), "CastleCinemaClient", "castlesidcup.com"),
      (UkRoster("CastleCinemaHackney"), "CastleCinemaClient", "thecastlecinema.com"),
      (UkRoster("ElectricCinemaLondon"), "ElectricCinemaClient", "www.electriccinema.co.uk"),
      (UkRoster("ElectricCinemaWhiteCity"), "ElectricCinemaClient", "www.electriccinema.co.uk"),
      (UkRoster("StephenJosephTheatreScarborough"), "SjtScarboroughClient", "sjt.uk.com"),
      (UkRoster("StarAndShadowCinemaNewcastle"), "DiaryProgrammeClient", "starandshadow.org.uk"),
      (UkRoster("CubeCinemaBristol"), "DiaryProgrammeClient", "www.cubecinema.com"),
      (UkRoster("TheFullartonCastleDouglas"), "FullartonClient", "thefullarton.co.uk"),
      (UkRoster("RobertBurnsCentreFilmTheatre"), "SquarespaceCinemaClient", "rbcfilmtheatre.co.uk"),
      (UkRoster("EmpireCinemaSandwich"), "WixEventsCinemaClient", "www.empiresandwich.co.uk"),
      (UkRoster("HollywoodPlazaScarborough"), "WooCommerceCinemaClient", "northbayplayhouse.co.uk"),
      (UkRoster("LeighFilmFactory"), "LeighFilmFactoryClient", "www.leighfilmfactory.com"),
      (UkRoster("SherborneCinemaGloucester"), "SherborneCinemaClient", "www.sherbornecinema.co.uk"),
      (UkRoster("Peckhamplex"), "PeckhamplexClient", "www.peckhamplex.london"),
      (UkRoster("TheNickelLondon"), "NickelLondonClient", "thenickel.co.uk"),
      (UkRoster("QueenSFilmTheatreBelfast"), "QftBelfastClient", "queensfilmtheatre.com"))
    ownSites.foreach { case (cinema, clientName, host) =>
      val client = catalog().all.find(_.cinema == cinema).value
      client.getClass.getSimpleName shouldBe clientName
      client.awaitingSource shouldBe false
      client.scrapeHosts shouldBe Set(host)
    }
  }

  // Two of those venues are Kino Digital's (Rye, Hawkhurst) and read the API behind the chain's own site: films, sessions and
  // the CMS config's checkout token (`KinoDigitalClientSpec`).
  it should "read the Kino Digital venues off the API behind their site, no longer awaiting a source" in {
    val kino = catalog().all.collect { case client: KinoDigitalClient => client }
    kino should have size 2
    kino.foreach(_.awaitingSource shouldBe false)
    kino.flatMap(_.sourceUrl).toSet shouldBe Set("https://www.kinodigital.co.uk/rye/", "https://www.kinodigital.co.uk/hawkhurst/")
    kino.flatMap(_.scrapeHosts).toSet shouldBe Set("www.kinodigital.co.uk")
  }

  // Four of those venues are IMC Cinemas (Ballymena, Enniskillen, Banbridge, Newtownards) and read the chain's own site, one
  // full-schedule page each (`ImcCinemasClientSpec`).
  it should "read the IMC venues off the chain's own site, no longer awaiting a source" in {
    val imc = catalog().all.collect { case client: ImcCinemasClient => client }
    imc should have size 4
    imc.foreach(_.awaitingSource shouldBe false)
    imc.flatMap(_.sourceUrl).distinct should have size 4
    imc.flatMap(_.scrapeHosts).toSet shouldBe Set("imc.ie")
    imc.find(_.cinema == UkRoster("IMCCinemaEnniskillen")).value.sourceUrl.value shouldBe "https://imc.ie/Schedule/Enniskillen/"
  }

  // Twenty-two of those venues are Omniplex cinemas (14 in Northern Ireland, 6 in England, Clydebank and Glasgow in Scotland) and
  // read the chain's own site, one venue page and one request for each other day of its calendar (`OmniplexClientSpec`).
  it should "read the Omniplex venues off the chain's own site, no longer awaiting a source" in {
    val omniplex = catalog().all.collect { case client: OmniplexClient => client }
    omniplex should have size 22
    omniplex.foreach(_.awaitingSource shouldBe false)
    omniplex.flatMap(_.sourceUrl).distinct should have size 22
    omniplex.flatMap(_.scrapeHosts).toSet shouldBe Set("www.omniplexcinemas.co.uk")
    omniplex.find(_.cinema == UkRoster("OmniplexDundonald")).value.sourceUrl.value shouldBe "https://www.omniplexcinemas.co.uk/cinema/showtimes/belfast"
  }

  // Six of those venues are CINEsync sites (Lumiere Romford, The Oxford Cinema, Central Fakenham, Palace Haverfordwest, Commodore
  // Aberystwyth, Scala Ilkeston) and read their own: the sitemap and each film page's JSON-LD (`CinesyncClientSpec`).
  it should "read the CINEsync venues off their own sites, no longer awaiting a source" in {
    val cinesync = catalog().all.collect { case client: CinesyncClient => client }
    cinesync should have size 7
    cinesync.foreach(_.awaitingSource shouldBe false)
    cinesync.flatMap(_.sourceUrl).distinct should have size 7
    cinesync.flatMap(_.scrapeHosts).toSet shouldBe Set("www.lumiereromford.com", "www.oxfordcinema.co.uk", "www.fakenhamcinema.co.uk", "www.haverfordwestcinema.co.uk", "www.commodorecinema.com", "www.scalailkeston.co.uk", "www.rioburnham.co.uk")
    cinesync.find(_.cinema == UkRoster("TheOxfordCinemaCafe")).value.sourceUrl.value shouldBe "https://www.oxfordcinema.co.uk/"
  }

  // Six of those venues are Scott Cinemas (Bridgwater, Newton Abbot, Barnstaple, Sidmouth, Exmouth, Bristol Westbury Park) and read their own
  // site, one `/nowshowing` page each (`ScottCinemasClientSpec`).
  it should "read the Scott Cinemas venues off their own sites, no longer awaiting a source" in {
    val scott = catalog().all.collect { case client: ScottCinemasClient => client }
    scott should have size 6
    scott.foreach(_.awaitingSource shouldBe false)
    scott.flatMap(_.sourceUrl).distinct should have size 6
    scott.flatMap(_.scrapeHosts).toSet shouldBe Seq("bridgwater", "newtonabbot", "barnstaple", "sidmouth", "exmouth", "bristolwestburypark").map(_ + ".scottcinemas.co.uk").toSet
    scott.find(_.cinema == UkRoster("RadwaySidmouth")).value.sourceUrl.value shouldBe "https://sidmouth.scottcinemas.co.uk/"
  }

  // Four of those venues are WTW Cinemas (Lighthouse Newquay, Plaza Truro, Regal Wadebridge, White River St Austell) and read their own site:
  // the cinema id and the Jacro plugin's full schedule (`WtwCinemasClientSpec`).
  it should "read the WTW Cinemas venues off their own site, no longer awaiting a source" in {
    val wtw = catalog().all.collect { case client: WtwCinemasClient => client }
    wtw should have size 4
    wtw.foreach(_.awaitingSource shouldBe false)
    wtw.flatMap(_.sourceUrl).distinct should have size 4
    wtw.flatMap(_.scrapeHosts).toSet shouldBe Set("wtwcinemas.co.uk")
    wtw.find(_.cinema == UkRoster("WTWPlazaTruro")).value.sourceUrl.value shouldBe "https://wtwcinemas.co.uk/truro/"
  }

  // Eight more were Jacro and Tapos family venues, each read off its own site: three Jacro-plugin sites (East Coast Lowestoft,
  // Strand Belfast, The Avenue Minehead: `JacroSiteClientSpec`), three on Tapos's own template (Rex Elland, Roxy Ulverston,
  // Picture House Keighley: `TaposProgrammeClientSpec`), Gwyn Hall Neath (`GwynHallClientSpec`) and the Depot Lewes
  // (`LewesDepotClientSpec`).
  it should "read the Jacro and Tapos family venues off their own sites, no longer awaiting a source" in {
    val all = catalog().all
    val jacro = all.collect { case client: JacroSiteClient => client }.filter(c => Seq("EastCoastCinemaLowestoft", "StrandArtsCentreBelfast", "TheAvenueCinemaMinehead").map(UkRoster(_)).contains(c.cinema))
    jacro should have size 3
    jacro.flatMap(_.scrapeHosts).toSet shouldBe Set("eastcoastcinema.co.uk", "strandartscentre.com", "sandbcinemas.co.uk")
    jacro.find(_.cinema == UkRoster("TheAvenueCinemaMinehead")).value.sourceUrl.value shouldBe "https://sandbcinemas.co.uk/minehead/"
    val tapos = all.collect { case client: TaposProgrammeClient => client }
    tapos should have size 3
    tapos.flatMap(_.scrapeHosts).toSet shouldBe Set("www.rexelland.co.uk", "roxyulverston.co.uk", "picturehousekeighley.co.uk")
    val others = all.filter(c => c.isInstanceOf[GwynHallClient] || c.isInstanceOf[LewesDepotClient])
    others should have size 2
    (jacro ++ tapos ++ others).foreach(_.awaitingSource shouldBe false)
    others.flatMap(_.scrapeHosts).toSet shouldBe Set("gwynhall.com", "lewesdepot.org")
  }

  // Eleven more: six on the Jacro plugin (Stag Sevenoaks, Baker Street Abergavenny, Coliseum Brecon, Cinemac Macclesfield, Palace
  // Cinderford, Westway Frome: `JacroSiteClientSpec`) and three on Veezi's sessions pages (Cinemarsh, Gateway Ross-on-Wye,
  // Zeffirellis Ambleside: `VeeziSessionsClientSpec`), the Empire Holyhead (`HolyheadCinemaClientSpec`) and the Forum Bridlington
  // (`BridlingtonForumClientSpec`).
  it should "read the small-platform venues off their own sites, no longer awaiting a source" in {
    val all = catalog().all
    val jacro = all.collect { case client: JacroSiteClient => client }.filter(c => Seq("StagSevenoaks", "BakerStreetCinemaAbergavenny", "ColiseumCinemaBrecon", "CinemacMacclesfield", "PalaceCinemaCinderford", "WestwayCinemaFrome").map(UkRoster(_)).contains(c.cinema))
    jacro should have size 6
    jacro.find(_.cinema == UkRoster("WestwayCinemaFrome")).value.sourceUrl.value shouldBe "https://sandbcinemas.co.uk/frome/"
    val veezi = all.collect { case client: VeeziSessionsClient => client }
    veezi should have size 6   // + the Palace Isle of Man and Curzon Sea Containers (2026-12-06), Kino Glenrothes (2026-12-07)
    veezi.flatMap(_.scrapeHosts).toSet shouldBe Set("ticketing.eu.veezi.com")
    veezi.flatMap(_.sourceUrl).distinct should have size 6   // one host, a sessions page of each venue's own
    val own = all.filter(c => c.isInstanceOf[HolyheadCinemaClient] || c.isInstanceOf[BridlingtonForumClient])
    own should have size 2
    own.find(_.cinema == UkRoster("ForumBridlington")).value.scrapeHosts shouldBe Set("www.bridforum.com", "eu.internet-ticketing.com")
    (jacro ++ veezi ++ own).foreach(_.awaitingSource shouldBe false)
  }

  // Phoenix East Finchley never had a showtime from Flicks; its own Savoy Systems box
  // office sells eight months ahead. Measured 2026-10-12, each Savoy venue wired here
  // lists at least as many showtimes on its own site as the live read model held from
  // Flicks, so it reads its own site.
  it should "wire UK Savoy Systems venues to their own box office" in {
    val c = catalog(direct = new FakeHttpFetch("savoy"), today = LocalDate.of(2026, 10, 12))
    val phoenix = c.all.find(_.cinema == UkRoster("PhoenixCinemaEastFinchley")).value
    phoenix shouldBe a [SavoyClient]
    phoenix.fetch().flatMap(_.showtimes) should have size 52
    // Ilkley had no Flicks showtime either; Savoy only sells its tickets, so its programme
    // is read off the box office's root page.
    val ilkley = c.all.find(_.cinema == UkRoster("IlkleyCinema")).value
    ilkley shouldBe a [SavoyClient]
    ilkley.sourceUrl.value shouldBe "https://book.ilkleycinema.co.uk/IlkleyCinema.dll/"
    ilkley.fetch().flatMap(_.showtimes) should have size 166
    val savoyVenues = c.all.collect { case s: SavoyClient => s.cinema }
    savoyVenues should have size 77
  }

  // The ICA never had a showtime from Flicks; its Spektrix box office sells two months
  // ahead. Measured 2026-10-12, each Spektrix venue wired here lists at least as many
  // films' showtimes on its own box office as the live read model held from Flicks.
  it should "wire UK Spektrix venues to their own box office" in {
    val c   = catalog(direct = new FakeHttpFetch("spektrix"), today = LocalDate.of(2026, 10, 12))
    val ica = c.all.find(_.cinema == UkRoster("InstituteOfContemporaryArts")).value
    ica shouldBe a [SpektrixClient]
    ica.fetch().flatMap(_.showtimes) should have size 209
    // The two buildings one client sells are two venues, each reading only its own.
    c.all.find(_.cinema == UkRoster("EmpireTheatreConsett")).value.fetch().flatMap(_.showtimes) should have size 23
    // The Plough Torrington never had a Flicks time; its Spektrix files films as "Film".
    c.all.find(_.cinema == UkRoster("PloughArtsCentreTorrington")).value.fetch().flatMap(_.showtimes) should have size 19
    // Derby QUAD's box office files its films bare; its own pages carry the rest.
    c.all.find(_.cinema == UkRoster("QuadDerby")).value shouldBe a [QuadDerbyClient]
    val spektrixVenues = c.all.collect { case s: SpektrixClient => s.cinema }
    spektrixVenues should have size 53
  }

  // Theatr Mwldan's three screens never had a Flicks showtime; its Ticketsolve feed sells
  // five months ahead. Measured 2026-10-12, each Ticketsolve venue wired here lists at
  // least as many showtimes in its feed as the live read model held from Flicks.
  it should "wire UK Ticketsolve venues to their own box office" in {
    val c      = catalog(direct = new FakeHttpFetch("ticketsolve"), today = LocalDate.of(2026, 10, 12))
    val mwldan = c.all.find(_.cinema == UkRoster("TheatrMwldanCardigan")).value
    mwldan shouldBe a [TicketsolveClient]
    mwldan.fetch().flatMap(_.showtimes) should have size 238
    c.all.find(_.cinema == UkRoster("NerveCentreLondonderry")).value.fetch().flatMap(_.showtimes) should have size 14
    val ticketsolveVenues = c.all.collect { case t: TicketsolveClient => t.cinema }
    ticketsolveVenues should have size 27
  }

  // Nova Cinema Woking's seven screens never had a Flicks showtime; its own home page
  // lists seven months of them.
  it should "wire Nova Cinema Woking to its own site" in {
    val c    = catalog(direct = new FakeHttpFetch("nova"), today = LocalDate.of(2026, 10, 12))
    val nova = c.all.find(_.cinema == UkRoster("NovaCinemaWoking")).value
    nova shouldBe a [NovaCinemaClient]
    nova.fetch().flatMap(_.showtimes) should have size 249
  }

  // BFI Southbank never had a Flicks showtime; the BFI's new cinemas site lists its four
  // NFT screens seven weeks ahead.
  it should "wire BFI Southbank to the BFI's cinemas site" in {
    val c   = catalog(direct = new FakeHttpFetch("bfi"), today = LocalDate.of(2026, 10, 12))
    val bfi = c.all.find(_.cinema == UkRoster("BfiLondonSouthbank")).value
    bfi shouldBe a [BfiCinemasClient]
    bfi.fetch().flatMap(_.showtimes) should have size 350
    // the BFI IMAX it also sells is the same site's other venue
    val imax = c.all.find(_.cinema == UkRoster("BfiLondonImax")).value
    imax shouldBe a [BfiCinemasClient]
    imax.fetch().flatMap(_.showtimes) should have size 55
  }

  // UK chain venues (Cineworld / Vue / Showcase / Everyman / Odeon) read their own sites,
  // with no aggregator behind them since flicks.co.uk was retired (2026-12-03).
  it should "wire UK chain venues to their own-site client, and US chain venues with flicks.us kept as the fallback" in {
    val c = catalog()
    c.all.find(_.cinema == UkRoster("CineworldSheffield")).value shouldBe a [CineworldClient]
    c.flicksFallbackSlugs.get(UkRoster("CineworldSheffield")) shouldBe None
    // Cineworld 87 + Vue 88 + Showcase 16 + Everyman 50 + Odeon 101 + Picturehouse 25 + Curzon 14 = 381 UK chain venues
    // (Odeon was 102 until Basingstoke closed on 31 Aug 2026 — see OdeonVenueMapSpec).
    val ukCinemas = Country.UnitedKingdom.cities.flatMap(_.cinemas).toSet
    c.all.count(s => s.listingFeed == ListingFeed.Chain && ukCinemas(s.cinema)) shouldBe 381
    // The US chain venues reachable without Zyte keep flicks.us as their fallback:
    //   Alamo 39 + Landmark 26 + Showcase US 13 = 78 (Alamo Naples closed 9 Sep 2026).
    // AMC and Regal are NOT among them — see the US chain test below for why.
    c.flicksFallbackSlugs should have size 78

    // Regal stays ON the aggregator, and must NOT carry a fallback entry either —
    // a flicks primary with a flicks fallback would just re-fetch the same URL on
    // failure. See the US chain test below for why it is not own-site.
    val northHollywood = UsRoster.flicksSlugByCinema
      .collectFirst { case (cinema, id) if id == FlicksCinemaSlug("regal-north-hollywood") => cinema }.value
    c.all.find(_.cinema == northHollywood).value shouldBe a [FlicksClient]
    c.flicksFallbackSlugs.get(northHollywood) shouldBe None

    // A Regal location Regal's own roster no longer lists is on flicks.us for a
    // second, independent reason, and carries no fallback entry either.
    val niles = UsRoster.flicksSlugByCinema
      .collectFirst { case (cinema, id) if id == FlicksCinemaSlug("regal-boulevard-centre-niles") => cinema }.value
    c.all.find(_.cinema == niles).value shouldBe a [FlicksClient]
    c.flicksFallbackSlugs.get(niles) shouldBe None
    c.flicksFallbackSlugs.keys.foreach { cin =>
      val primary = c.all.find(_.cinema == cin).value
      primary should not be a [FlicksClient]      // moved off the aggregator onto an own-site chain source
      primary.listingFeed shouldBe ListingFeed.Chain
    }
  }

  // The US mid-tier chains, same arrangement — own-site PRIMARY with flicks.us
  // kept as the fallback. Two things can silently break here that the UK wiring
  // cannot: the fallback MARKET (a US venue handed to a UK FlicksClient would ask
  // flicks.co.uk for an American slug and 404 forever — a fallback that looks
  // wired and never fires), and the venue mapping itself, since US cinemas are
  // built at runtime from data/us/venues.json and are matched by DISPLAY NAME.
  it should "wire US chain venues to their own-site client with flicks.us kept as the fallback" in {
    val c = catalog()

    def primaryFor(name: String) =
      c.all.find(_.cinema.displayName == name).value

    primaryFor("Alamo Drafthouse Lakeline") shouldBe a [AlamoDrafthouseClient]
    primaryFor("Landmark Nuart Theatre") shouldBe a [GatsbyBoxOfficeClient]
    primaryFor("Showcase Legacy Place Dedham") shouldBe a [GatsbyBoxOfficeClient]

    // AMC is the exception: its origins are GEO-FENCED to the United States.
    // www.amctheatres.com and graph.amctheatres.com answer 200 to a US IP and
    // refuse every European one — measured 2026-08-30 from a Polish residential IP
    // (403 Cloudflare on 29 of 29 sampled venues, `/robots.txt` included), from the
    // Decodo pool (connection reset) and from Zyte's FI/DE/GB/PL pools, against 200
    // on Zyte US. The worker egresses from Hetzner Helsinki, so `flicksFetch` — the
    // Decodo residential path AmcClient was wired through — cannot reach it: in
    // prod it produced 144 failures and ZERO usable scrapes before being reverted.
    //
    // Regal (www.regmovies.com) is geo-fenced the same way and fails on the same
    // three paths. Zyte's default pool DOES clear it, which is how it was wired —
    // but flicks.us already serves every one of these venues, so Zyte is a cost
    // with an alternative rather than a last resort, and both chains sit on the
    // aggregator until a US egress exists.
    primaryFor("AMC Town Center 20") shouldBe a [FlicksClient]
    primaryFor("AMC CLASSIC Columbus 12") shouldBe a [FlicksClient]
    c.all.count(_.isInstanceOf[AmcClient]) shouldBe 0
    c.all.count(_.isInstanceOf[RegalClient]) shouldBe 0

    val usFallbacks = c.flicksFallbackSlugs.filter { case (cin, _) =>
      UsChainVenues.all.contains(cin.displayName)
    }
    usFallbacks should have size 78
    // Every US chain venue falls back to the US market, never the UK one.
    all(usFallbacks.values.map(_.market).toSeq) shouldBe FlicksMarket.UnitedStates
    // …and to the very slug it used to be catalogued under, derived rather than
    // restated, so primary and fallback cannot drift about which venue they mean.
    usFallbacks.foreach { case (cin, fallback) =>
      fallback.slug shouldBe UsRoster.flicksSlugByCinema(cin)
      c.all.find(_.cinema == cin).value should not be a [FlicksClient]
    }
  }

  // ACME Screening Room was retired as closed on 2026-10-12 off flicks.us's 404 alone
  // while its own site sold a festival. Its primary is that site now, with NO Flicks
  // fallback: a fallback that can only 404 would corroborate the next false closure,
  // so the closure sweep has to judge the venue on its own site's answers.
  it should "scrape ACME Screening Room off its own site, with no flicks.us fallback" in {
    val c    = catalog()
    val acme = UsRoster.byDisplayName("ACME Screening Room Lambertville")
    val primary = c.all.find(_.cinema == acme).value
    primary shouldBe a [SquarespaceEventsClient]
    primary.sourceUrl shouldBe Some("https://www.acmescreeningroom.org/now-playing")
    c.flicksFallbackSlugs.get(acme) shouldBe None
  }

  // Acme Theatre Riverton was retired as closed on the same flicks.us 404 while
  // barrycinemas.com sold its screenings. Same shape: its own CinemaPlus site, no fallback.
  // Barry's other two houses stay on Flicks, which lists them to the same day.
  it should "scrape Acme Theatre Riverton off Barry Cinemas' own site, with no flicks.us fallback" in {
    val c    = catalog()
    val acme = UsRoster.byDisplayName("Acme Theatre Riverton")
    val primary = c.all.find(_.cinema == acme).value
    primary shouldBe a [CinemaPlusClient]
    primary.sourceUrl shouldBe Some("https://barrycinemas.com/acme-theater-riverton")
    c.flicksFallbackSlugs.get(acme) shouldBe None
    c.all.find(_.cinema == UsRoster.byDisplayName("Gem Theatre Riverton")).value shouldBe a [FlicksClient]
  }

  // flicks.us's page for Southgate Cinema 6 (Liberal, KS) lists Sequoyah Cinema 9's (Garden City)
  // sessions, every one booked on tickets.sequoyah9.com (DuplicateVenueListing, us, 2026-11-17).
  // It is read off its own site, with no Flicks fallback to bring the copy back; Sequoyah, which
  // Flicks lists right, stays on Flicks.
  it should "scrape Southgate Cinema 6 Liberal off its own site, with no flicks.us fallback" in {
    val c         = catalog()
    val southgate = UsRoster.byDisplayName("Southgate Cinema 6 Liberal")
    val primary   = c.all.find(_.cinema == southgate).value
    primary shouldBe a [MitchellTheatresClient]
    primary.sourceUrl shouldBe Some("https://www.southgate6.com/index")
    c.flicksFallbackSlugs.get(southgate) shouldBe None
    c.all.find(_.cinema == UsRoster.byDisplayName("Sequoyah Garden City 9")).value shouldBe a [FlicksClient]
  }

  // The same mix-up in the same circuit: flicks.us's page for Oasis Cinema 9 (Nogales, AZ) lists Chisholm Trail 8's
  // (Newton, KS) sessions, booked on tickets.chisholmtrail8.com (DuplicateVenueListing, us, 2026-12-10; Alert backtest #105).
  it should "scrape Oasis Cinema 9 Nogales off its own site, with no flicks.us fallback" in {
    val c       = catalog()
    val oasis   = UsRoster.byDisplayName("Oasis Cinema 9 Nogales")
    val primary = c.all.find(_.cinema == oasis).value
    c.all.find(_.cinema == UsRoster.byDisplayName("Chisholm Trail Newton")).value shouldBe a [FlicksClient]
    thePoint {
      primary shouldBe a [MitchellTheatresClient]
      primary.sourceUrl shouldBe Some("https://www.oasiscinema9.com/index")
      c.flicksFallbackSlugs.get(oasis) shouldBe None
    }
  }

  // US chain venues are matched by DISPLAY NAME, which makes a typo silent: the
  // name simply never matches, the venue quietly stays on flicks.us, and nothing
  // fails. Worse, `UsRoster` QUALIFIES a display name that collides with a Polish,
  // UK or German venue (appending its state), so a future roster collision could
  // rename one out from under these maps. Pin that every mapped name is real.
  it should "name only venues that actually exist in the US roster" in {
    val unknown = UsChainVenues.all.filterNot(UsRoster.byDisplayName.contains)
    withClue("these UsChainVenues names match no US roster venue, so they silently stay on flicks.us: ") {
      unknown shouldBe empty
    }
    UsChainVenues.all should have size 78
  }

  // A NEW CHAIN ORIGIN MUST ARRIVE PACED. HostPolicy rows match by host SUFFIX, so
  // a host with no row of its own is not paced at all — the exact condition that
  // produced this repo's self-inflicted 429 storm on flicks.co.uk. Asserting the
  // three literal hosts would not catch the case that actually bites (someone adds
  // a fourth US chain and forgets the row), so this reads the hosts off the
  // scrapers themselves and demands a pace for each.
  it should "pace every host the US chain primaries fetch from" in {
    val c = catalog()
    val chainHosts = c.all
      .filter(s => UsChainVenues.all.contains(s.cinema.displayName))
      .flatMap(_.scrapeHosts)
      .distinct
    chainHosts should contain theSameElementsAs
      Seq("drafthouse.com", "www.showcasecinemas.com", "www.landmarktheatres.com")
    chainHosts.foreach { host =>
      withClue(s"$host has no HostPolicy pace row, so it is UNPACED: ") {
        _root_.tools.PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(_root_.tools.Env.of()).hostPace)(s"https://$host/") should not be empty
      }
    }
  }

  // ── Spain: Ocine on its own ticketing servers ────────────────────────────────

  // SensaCine theaterId -> the venue's own ticketing host. Twelve of these had
  // NEVER carried a real programme on SensaCine (its per-venue page advertised no
  // days at all, 2026-09-25), so the Ocine venues read their chain's own API
  // instead. Keyed by theaterId, not display name, because `SpanishRoster`
  // qualifies a name that collides with another country's and the id is stable.
  private val OcineHosts: Map[String, String] = Map(
    "E0651" -> "tickets.ocinearenys.es",
    "E0462" -> "tickets.ocineblanes.es",
    "E0509" -> "tickets.ocinegavarres.es",
    "E0362" -> "tickets.ocinegirona.es",
    "E0507" -> "tickets.ocinegranollers.es",
    "E0713" -> "tickets.ocinemagic.es",
    "E0537" -> "tickets.ocinemendibil.es",
    "E0554" -> "tickets.ocineplatjadaro.es",
    "E2900" -> "tickets.ocineplazaeboli.es",
    "E0474" -> "tickets.ocinepremiumaqua.es",
    "E1045" -> "tickets.ocinepremiumbahiareal.es",
    "E0925" -> "tickets.ocinepremiumestepark.es",
    "E0796" -> "tickets.ocinerioshopping.es",
    "E0556" -> "tickets.ocineroquetes.es",
    "E0787" -> "tickets.ocineserrallo.es",
    "E1004" -> "tickets.ocineurbanxmadrid.es",
    "E0727" -> "tickets.ocinevilaseca.es",
  )

  // (page slug, display name, cartelera) of the chain's venues SensaCine does
  // not list at all, so the harvest never had them: the roster adds them from
  // `data/spain/ocine.json`, and their own server is their only source. Each
  // server verified 2026-09-25 to list 15-27 films. Porto Pi's answers only on
  // :8444 — the port its own site links, 443 never connects — so the port has to
  // survive into the URL the scraper fetches.
  private val UnlistedOcine: Seq[(String, String, String)] = Seq(
    ("el-ejido",                   "Ocine Copo",                     "https://tickets.ocinecopo.es/"),
    ("el-vendrell",                "Ocine El Vendrell",              "https://tickets.ocinevendrell.es/"),
    ("las-palmas-de-gran-canaria", "Ocine Premium 7 Palmas",         "https://tickets.ocinepremium7palmas.es/"),
    ("vigo",                       "Ocine Premium Gran Vía de Vigo", "https://tickets.ocinepremiumgranvia.es/"),
    ("lleida",                     "Ocine Premium Lleida",           "https://tickets.ocinepremiumlleida.es/"),
    ("gijon",                      "Ocine Premium Los Fresnos",      "https://tickets.ocinepremiumlosfresnos.es/"),
    ("palma-de-mallorca",          "Ocine Premium Porto Pi",         "https://tickets.ocinepremiumportopi.es:8444/"),
    ("alcala-de-henares",          "Ocine Quadernillos",             "https://tickets.ocinequadernillos.es/"),
    ("madrid",                     "Ocine Urban Caleido",            "https://tickets.ocineurbancaleido.es/"),
  )

  private def spanishVenue(theaterId: String): Cinema = WebediaVenues.at(models.SpanishRoster.theaterIdByCinema, WebediaTheaterId(theaterId))

  "Spain's Ocine venues" should "each read the chain's own ticketing server, not SensaCine" in {
    val c = catalog()
    OcineHosts.foreach { case (theaterId, host) =>
      val venue    = spanishVenue(theaterId)
      val scrapers = c.all.filter(_.cinema == venue)
      withClue(s"${venue.displayName} ($theaterId): ") {
        scrapers should have size 1
        scrapers.head.scrapeHosts shouldBe Set(host)
      }
    }
  }

  it should "add the chain's venues SensaCine does not list, on their town's page, on their own server" in {
    val c = catalog()
    UnlistedOcine.foreach { case (page, name, cartelera) =>
      withClue(s"$name: ") {
        val venue = Country.Spain.bySlug(CitySlug(page)).cinemas.find(_.displayName == name)
          .getOrElse(fail(s"not in the roster under $page"))
        val scrapers = c.all.filter(_.cinema == venue)
        scrapers should have size 1
        scrapers.head.sourceUrl shouldBe Some(cartelera)
      }
    }
  }

  // taquilla.com serves the chain venues whose Taquilla calendar is a superset of
  // SensaCine's (data/spain/taquilla.json, measured 2026-10-12): mk2 El Ingenio's
  // ran to 2027-02-23, SensaCine's to 2026-10-15, with 123 vs 122 sessions on the
  // near fortnight. SensaCine stays the fallback.
  "Spain's Taquilla venues" should "read taquilla.com, keeping SensaCine as their fallback" in {
    val c       = catalog()
    val ingenio = spanishVenue("E0433")
    val scrapers = c.all.filter(_.cinema == ingenio)
    scrapers should have size 1
    scrapers.head.sourceUrl shouldBe Some("https://www.taquilla.com/velez-malaga/mk2-cines-el-ingenio-velez-malaga")
    scrapers.head.scrapeHosts shouldBe Set("www.taquilla.com")
    c.spanishSensacineFallback.get(ingenio) shouldBe Some(WebediaTheaterId("E0433"))
    c.sensacineScraper(WebediaTheaterId("E0433"), ingenio).scrapeHosts shouldBe Set("www.sensacine.com")
    c.spanishSensacineFallback.size shouldBe 70   // 60 Taquilla venues, 10 Artesiete
    // A pair the name rule left for review, decided by the page's address: the
    // Campanar page is the row SensaCine serves, not its idle duplicate.
    c.all.find(_.cinema == spanishVenue("E0773")).value.scrapeHosts shouldBe Set("www.taquilla.com")
    c.all.find(_.cinema == spanishVenue("E0248")).value.scrapeHosts shouldBe Set("www.sensacine.com")
  }

  // Cinesa's Taquilla calendar ends four days out while SensaCine's runs a month:
  // moving it would trade the month for nothing.
  it should "leave Cinesa on SensaCine" in {
    val c = catalog()
    val manoteras = spanishVenue("E0646")
    c.all.find(_.cinema == manoteras).value.scrapeHosts shouldBe Set("www.sensacine.com")
    c.spanishSensacineFallback.get(manoteras) shouldBe None
  }

  it should "pace taquilla.com" in {
    _root_.tools.PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(_root_.tools.Env.of()).hostPace)(
      "https://www.taquilla.com/json2/search/calendar") should not be empty
  }

  // Artesiete's own venue pages sell two months out with room and format on every
  // session (data/spain/artesiete.json). Two trade under other names on SensaCine:
  // Multicines Úbeda and Multicines Bahia Mar. Segovia's subdomain, timing out on
  // 2026-10-12's first try, answered (from the worker's IP too) on the retry.
  "Spain's Artesiete venues" should "read the chain's own venue page, keeping SensaCine as their fallback" in {
    val c = catalog()
    Seq(
      "E0716" -> "https://segovia.artesiete.es/Cine/13/Artesiete-Segovia",
      "E0723" -> "https://terrazas.artesiete.es/Cine/1/Artesiete-terrazas",
      "E1041" -> "https://latorre.artesiete.es/Cine/21/Artesiete-La-Torre",
      "E0538" -> "https://ubeda.artesiete.es/Cine/20/Cines-Ubeda",
      "E0491" -> "https://bahia.artesiete.es/Cine/33/Artesiete-Bahia",
    ).foreach { case (theaterId, page) =>
      val venue = spanishVenue(theaterId)
      withClue(s"${venue.displayName}: ") {
        c.all.filter(_.cinema == venue).map(_.sourceUrl) shouldBe Seq(Some(page))
        c.spanishSensacineFallback.get(venue) shouldBe Some(WebediaTheaterId(theaterId))
      }
    }
  }

  // Two venues no aggregator lists read their own sites (harvest_sources.py's OWN_SITES),
  // Filmstarts and kinoprogramm.com still behind them.
  "Germany's own-site venues" should "read the venue's own page first" in {
    val c = catalog()
    def venue(tid: String) = WebediaVenues.at(models.GermanRoster.theaterIdByCinema, WebediaTheaterId(tid))
    Seq("A2231" -> "https://www.steinhaus-bautzen.de/kino", "A1072" -> "https://rex-schifferstadt.de/").foreach {
      case (tid, page) =>
        withClue(s"$tid: ")(c.all.filter(_.cinema == venue(tid)).map(_.sourceUrl) shouldBe Seq(Some(page)))
        c.germanFallbackFeeds.get(venue(tid)).value.head shouldBe GermanFeed.Filmstarts(WebediaTheaterId(tid))
    }
  }

  "Germany's venues" should "be scraped under the town page they are on, with their fallback chain kept" in {
    // The pages were 35 km regions until 2026-10: the Main-Taunus Kinopolis was on
    // /frankfurt-am-main/; Sulzbach (Taunus) clusters with Hofheim now.
    val c        = catalog()
    val venue    = WebediaVenues.at(models.GermanRoster.theaterIdByCinema, WebediaTheaterId("A0831"))
    val scrapers = c.byCity(de("hofheim-am-taunus")).filter(_.cinema == venue)
    scrapers should have size 1
    // its measured primary (venue-sources.json), Cineamo, with kinoheld's facts for the showings it bills bare
    scrapers.head.scrapeHosts shouldBe Set("api.cineamo.com", "next-live.kinoheld.de", "www.kinoheld.de")
    c.byCity.get(de("frankfurt-am-main")).value.map(_.cinema) should not contain venue
    // Every German page the web tier serves has its scrapers under the same slug,
    // and the fallback is still found for venues that moved pages.
    Country.Germany.cities.foreach { city =>
      withClue(s"${city.slug}: ")(c.byCity.get(city).value.map(_.cinema).toSet shouldBe city.cinemas.toSet)
    }
    // Kulmbach was on /bayreuth/'s region and is on its cluster now — a venue's
    // fallback is keyed by the venue, so moving pages leaves it alone.
    c.germanFallbackFeeds.get(models.Cinema.byDisplayName("Cineplex Kulmbach")).value
      .collect { case GermanFeed.Kinoprogramm(path) => path } should not be empty
  }

  "The US's venues" should "be scraped under the town page they are on, across a state line where it runs" in {
    // The pages were 75 km metros cut at state lines until 2026-10: Hudson, Wisconsin's
    // cinema was on /minneapolis-st-paul-wisconsin/; it clusters with Woodbury, Minnesota now.
    val c      = catalog()
    val hudson = UsRoster.byDisplayName("Hudson 12 Theatre")
    c.byCity(us("woodbury")).map(_.cinema) should contain (hudson)
    Country.UnitedStates.bySlug.get(CitySlug("minneapolis-st-paul-wisconsin")) shouldBe None
    // Every US page the web tier serves has its scrapers under the same slug.
    Country.UnitedStates.cities.foreach { city =>
      withClue(s"${city.slug}: ")(c.byCity.get(city).value.map(_.cinema).toSet shouldBe city.cinemas.toSet)
    }
  }

  // Babylon Mitte is why Germany chooses a source per venue: on 2026-10-11 Filmstarts listed
  // 34 of its shows in the next fortnight, Cineamo and kinoheld 50, and Cineamo's ran to
  // June 2027 (data/germany/venue-sources.json).
  it should "serve Babylon Mitte from Cineamo, falling back to kinoheld, Filmstarts, then kinoprogramm.com" in {
    val c       = catalog()
    val babylon = models.Cinema.byDisplayName("Babylon (Mitte)")
    c.byCity(pageOf(babylon)).filter(_.cinema == babylon).map(_.sourceKey) shouldBe Seq(Some("api.cineamo.com/cinema/997"))
    c.germanFallbackFeeds(babylon).map(_.label) shouldBe Seq("kinoheld", "Filmstarts", "Kinoprogramm")
  }

  // Cineamo bills a film its operator never linked as a bare title; kinoheld's show of the same screening often states
  // its year, director and running time (SecondFeedFacts).
  it should "lend kinoheld's facts to the showings a Cineamo-primary venue bills bare, where the venue sells through kinoheld" in {
    val c        = catalog()
    def primary(name: String) = { val cinema = models.Cinema.byDisplayName(name); c.byCity(pageOf(cinema)).filter(_.cinema == cinema).loneElement }
    val babylon  = primary("Babylon (Mitte)")
    babylon shouldBe a[SecondFeedFacts]
    babylon.scrapeHosts should contain allOf ("api.cineamo.com", "next-live.kinoheld.de")
    // a venue kinoheld itself serves as primary lends nothing to itself
    primary("Raststätte") should not be a[SecondFeedFacts]
  }

  // Bochum was on no German page until the 2026-10 harvest: Filmstarts lists its cinemas, its
  // directory never linked the city. A venue Filmstarts does not list at all is scraped off the
  // feed that found it.
  it should "scrape the venues the harvest found: Bochum's off their measured primary, kinoheld's own off kinoheld" in {
    val c = catalog()
    c.byCity(de("bochum")).map(_.cinema.displayName) should have size 6
    val raststaette = models.Cinema.byDisplayName("Raststätte")
    c.byCity(de("aachen")).filter(_.cinema == raststaette).map(_.sourceKey) shouldBe Seq(Some("kinoheld.de/cinema/2417"))
  }

  it should "keep Filmstarts, then kinoprogramm.com, for a venue the measurement has no row for" in {
    GermanSources.of("A9999", Some("/kino/x/y-1")) shouldBe Seq(GermanFeed.Filmstarts(WebediaTheaterId("A9999")), GermanFeed.Kinoprogramm("/kino/x/y-1"))
  }

  // kinoheld's "Filmwelt Grünstadt" (695) served Luxor Heidelberg's programme under Grünstadt's name, every show
  // booking ticket-cloud.de/Luxor-Heidelberg (data/germany/scripts/feed_mirrors.py): a feed that is another venue's
  // programme is no source of the venue, which its next feed, its own, serves.
  it should "serve no venue from a feed data/germany/feed-mirrors.json records as another venue's programme" in {
    def json(path: String) = Using.resource(scala.io.Source.fromFile(path)(using Codec.UTF8))(s => play.api.libs.json.Json.parse(s.mkString))
    val copies  = (json("data/germany/feed-mirrors.json") \ "copies").as[Seq[play.api.libs.json.JsObject]]
    val retired = json("data/germany/retired.json").as[play.api.libs.json.JsObject].keys
    copies.map(c => (c \ "venue").as[String]) should contain ("A2700")
    copies.foreach { copy =>
      val (venue, source, handle) = ((copy \ "venue").as[String], (copy \ "source").as[String], (copy \ "handle").as[String])
      if !retired(venue) then withClue(s"$venue ${(copy \ "name").as[String]} still served by $source $handle: ") {
        GermanSources.of(venue, None).collect {
          case GermanFeed.Kinoheld(v) if source == "kinoheld" && v.cinemaId.value == handle => v.cinemaId.value
          case GermanFeed.Cineamo(id) if source == "cineamo" && id.value == handle   => id.value
        } shouldBe empty
      }
    }
    GermanSources.of("A2700", None).headOption shouldBe Some(GermanFeed.Cineamo(services.cinemas.common.CineamoClient.CinemaId("448")))
  }

  it should "pace every Ocine ticketing host" in {
    (OcineHosts.values ++ UnlistedOcine.map(_._3).flatMap(CinemaScraper.hostsOf(_))).foreach { host =>
      withClue(s"$host has no HostPolicy pace row, so it is UNPACED: ") {
        _root_.tools.PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(_root_.tools.Env.of()).hostPace)(s"https://$host/api/v1/sessions") should not be empty
      }
    }
  }

  // Ocine Tudela's ticketing server did not answer on 443 (connect timeout,
  // 2026-09-25) while SensaCine lists its full week, so it stays on SensaCine.
  it should "leave the Ocine venues without a reachable own server on SensaCine" in {
    val c = catalog()
    Seq("E0317").foreach { theaterId =>
      val venue = spanishVenue(theaterId)
      withClue(s"${venue.displayName}: ") {
        c.all.find(_.cinema == venue).value.scrapeHosts shouldBe Set("www.sensacine.com")
      }
    }
  }

  // The venues we could NOT verify against a chain's own roster must stay on the
  // aggregator. Wiring one to a chain client on a guessed id would 404 it into a
  // permanently red venue; leaving it on flicks.us keeps it working. This one is
  // in our roster but absent from its chain's own venue list (the other two have since closed).
  it should "leave the unmapped chain venues on flicks.us" in {
    val c = catalog()
    Seq("Landmark Plaza Frontenac Cinema")
      .foreach { name =>
        withClue(s"$name should still be a FlicksClient: ") {
          c.all.find(_.cinema.displayName == name).value shouldBe a [FlicksClient]
        }
      }
  }

  // Cineworld + Vue are Cloudflare-403'd from our Fly datacenter IP (verified in
  // prod 2026-07-27 — the pre-merge check tested the roster from a residential IP,
  // not the data endpoints from Fly), so their scrapes MUST egress through the
  // residential seam, never the shared `http`. A leak onto `http` would 403 every
  // UK chain scrape from prod. The `probe` seams throw a tagged error, so catching
  // it proves which fetch the scraper actually used.
  it should "route Cineworld through the flicks residential seam, not the shared http" in {
    val ex = intercept[Exception] {
      catalog(flicks = probe("FLICKS")).all.find(_.cinema == UkRoster("CineworldSheffield")).value.fetch()
    }
    seamChain(ex) should include ("SEAM:FLICKS")
  }

  it should "route Vue through the host-sticky vue residential seam, not the shared http" in {
    val ex = intercept[Exception] {
      catalog(vue = probe("VUE")).all.find(_.cinema == UkRoster("VueCinemasSheffield")).value.fetch()
    }
    seamChain(ex) should include ("SEAM:VUE")
  }

  // Odeon's Vista `ocapi` backend was the one UK chain that reached the origin from
  // our datacenter IP, so it was wired on the shared `http`. The 2026-08-29 move off
  // Fly changed the egress IP and Cloudflare now serves it an "Attention Required"
  // 403 — the identical unauthenticated GET returns 401 (i.e. reaches the origin)
  // from a residential IP and from every Decodo port — which took all 102 Odeon
  // venues red at once. So it must egress residential like Cineworld/Vue. A token is
  // supplied because the client throws before fetching without one, which would make
  // this pass for the wrong reason.
  it should "route Odeon through the odeon residential seam, not the shared http" in {
    val ex = intercept[Exception] {
      catalog(odeon = probe("ODEON"), odeonToken = Some("jwt"))
        .all.find(_.cinema == UkRoster("OdeonCinemaActon")).value.fetch()
    }
    seamChain(ex) should include ("SEAM:ODEON")
  }

  // Curzon's `digital-api.curzon.com` is the same Vista ocapi behind the same Cloudflare, so its venues ride the same
  // residential seam; a token is supplied for the reason above.
  it should "route Curzon through the Vista residential seam, not the shared http" in {
    val ex = intercept[Exception] {
      catalog(odeon = probe("CURZON"), curzonToken = Some("jwt"))
        .all.find(_.cinema == UkRoster("CurzonSoho")).value.fetch()
    }
    seamChain(ex) should include ("SEAM:CURZON")
  }

  // KinoPort was moved onto Filmweb (id 1735) when a 2026-06 rebuild retired its
  // gcsw.pl/kino/ programme alias — and Filmweb then went silently empty for it,
  // serving `[]` on every date while the venue screened five films a day. It now
  // reads GCSW's own repertoire post again, via the WP REST route. Guard the
  // seam: it must read gcsw.pl, never fall back to the empty Filmweb source.
  it should "scrape KinoPort off gcsw.pl, not the silently-empty Filmweb source" in {
    val scraper = catalog(biletyna = "kino-kameralne").all.find(_.cinema == KinoPort).value
    scraper.scrapeHosts should contain ("gcsw.pl")
    scraper.scrapeHosts should not contain "www.filmweb.pl"
  }

  // Both venues renamed themselves away from "Kino …" in bilety24's own slug
  // (`kino-piast-w-ostrzeszowie-601` → `ostrzeszowskie-centrum-kultury-601`,
  // `kino-wisla-w-brzeszczach-1539` → `osrodek-kultury-w-brzeszczach-1539`),
  // keeping the numeric id. bilety24 currently 301s the old slug to the new one,
  // so nothing was broken — but an aggregator that stops honouring a retired
  // slug is exactly how the Helios rename turned into 0 films, and depending on
  // someone else's redirect is a dependency we don't need. Address them by the
  // slug they publish today.
  //
  // A 2026-09-23 sweep found 47 more organisers wired by a slug bilety24 only
  // 301s: 14 older venues that had renamed since, and 33 of the ~50 the
  // regional-hubs commit added, whose slugs were composed from the venue name
  // rather than copied off bilety24. One of each is pinned here.
  it should "address the renamed bilety24 organisers by their canonical slug, not the redirecting one" in {
    val scrapers = catalog(biletyna = "kino-kameralne").byCity.values.flatten.toSeq
    def sourceUrlOf(cinema: Cinema): String = scrapers.find(_.cinema == cinema).value.sourceUrl.value

    sourceUrlOf(KinoPiastOstrzeszow) shouldBe
      "https://www.bilety24.pl/kino/organizator/ostrzeszowskie-centrum-kultury-601"
    sourceUrlOf(KinoWislaBrzeszcze) shouldBe
      "https://www.bilety24.pl/kino/organizator/osrodek-kultury-w-brzeszczach-1539"
    sourceUrlOf(KinoEcho) shouldBe
      "https://www.bilety24.pl/kino/organizator/kino-echo-1159"
    sourceUrlOf(KinoMewaBudzyn) shouldBe
      "https://www.bilety24.pl/kino/organizator/gminny-osrodek-kultury-685"
  }

  // Braniewo's Baszta was wired (2026-06) to bilety24 organiser 477 — Kino
  // Baszta in Środa Wielkopolska — under another slug, so Elbląg's page listed
  // Środa's programme. One scraper per upstream listing is now held for every
  // source by `services.cinemas.roster.CinemaRosterAuditSpec`.
  it should "scrape Braniewo's Baszta off its own Filmweb id, not Środa Wielkopolska's bilety24 organiser" in {
    val scraper = catalog(biletyna = "kino-kameralne").byCity(pageOf(KinoBaszta)).find(_.cinema == KinoBaszta).value
    scraper shouldBe a [FilmwebShowtimesClient]
    scraper.sourceUrl.value should endWith ("-2352")
  }

  // Kino nad Wartą is Miejski Dom Kultury w Kole (Słowackiego 5), whose own
  // bilety24 organiser is 1621. The June wiring used 1626 — Konińskie Centrum
  // Kultury, Kino Studyjne Centrum's source — so Koło listed Konin's programme
  // showtime for showtime; Filmweb 1526 is the right venue but lists only a day
  // or two of it (one screening in the next ten days, against bilety24's month).
  it should "scrape Koło's Kino nad Wartą off its own bilety24 organiser, not Konin's or Filmweb's" in {
    val scraper = catalog(biletyna = "kino-kameralne").byCity(pageOf(KinoNadWarta)).find(_.cinema == KinoNadWarta).value
    scraper shouldBe a [Bilety24OrganizerClient]
    scraper.sourceKey.value shouldBe "bilety24.pl/kino/organizator/1621"
  }

  // The one Konin-catchment venue still on Filmweb; its capture is replayed in KoninFilmwebShowtimesSpec.
  it should "scrape Kleczew's Kino Zachęta off Filmweb id 2405" in {
    val scraper = catalog().byCity(pageOf(KinoZacheta)).find(_.cinema == KinoZacheta).value
    scraper shouldBe a [FilmwebShowtimesClient]
    scraper.sourceUrl.value should endWith ("-2405")
  }

  // Filmweb's "Etiuda OBK" (3024) is the same screen as bilety24's MCK Ostrowiec
  // organiser (Siennieńska 54, identical showtimes), which lists its whole
  // programme — so wiring both showed Kino Etiuda twice under two names.
  it should "scrape Ostrowiec's Kino Etiuda once, off its bilety24 organiser" in {
    val etiudas = catalog(biletyna = "kino-kameralne").byCity(pl("ostrowiec-swietokrzyski"))
      .filter(_.cinema.displayName.contains("Etiuda"))
    etiudas.map(_.cinema.displayName) shouldBe Seq("Kino Etiuda")
    etiudas.head shouldBe a [Bilety24OrganizerClient]
  }

  // Końskie's culture centre lists its cinema hall and its stage hall on two
  // biletyna pages. The stage hall screens the odd film, so it was wired as a
  // second cinema — one venue shown twice under two names. It is ONE cinema read
  // off both pages, each showtime tagged with its hall.
  it should "scrape Końskie's culture centre as one cinema off both its halls' pages" in {
    val konskie = catalog(biletyna = "08-06-2026").byCity(pageOf(KinoKoneckieCentrumKultury)).filter(_.cinema.displayName.startsWith("Koneckie"))
    konskie.map(_.cinema) shouldBe Seq(KinoKoneckieCentrumKultury)
    val venue = konskie.head.asInstanceOf[MultiListingScraper]
    venue.listings.flatMap(_.sourceUrl) shouldBe Seq(
      "https://biletyna.pl/Konskie/Koneckie-Centrum-Kultury-sala-kinowa",
      "https://biletyna.pl/Konskie/Koneckie-Centrum-Kultury-sala-widowiskowa")
    Cinema.all.map(_.displayName).filter(_.startsWith("Koneckie")) shouldBe Seq("Koneckie Centrum Kultury")
    venue.fetch().flatMap(_.showtimes).flatMap(_.room).toSet shouldBe Set("sala kinowa", "sala widowiskowa")
  }

  // A `Cinema` that's modelled (so it shows on the web/in a city) but has no
  // scraper is silently never populated — the city renders empty forever. This
  // also catches a `City.slug` ↔ `byCity` key mismatch: `catalog.all` resolves
  // scrapers by `c.slug`, so a typo drops that city's cinemas out of `all`.
  it should "wire a scraper for every modelled cinema" in {
    // Over the WHOLE `byCity` map (every modelled city, including UK cities that
    // are currently disabled and so absent from the live `catalog.all`), not the
    // live subset — otherwise a disabled city's unwired cinema would slip by.
    val scraped  = catalog(biletyna = "kino-kameralne").byCity.values.flatten.map(_.cinema).toSet
    val modelled = Cinema.all.toSet
    withClue(s"modelled but unscraped: ${(modelled diff scraped).map(_.displayName).toSeq.sorted}") {
      (modelled diff scraped) shouldBe empty
    }
  }

  // The scrape handler keys its scrapers by cinema (`ScrapeWiring.scrapeCinemaHandler`'s
  // `.toMap`), so a cinema wired twice — under two cities, or twice in one group — keeps
  // only the last scraper and the other is never run, silently. A venue read off several
  // sources is ONE scraper (`MultiListingScraper`, Końskie above).
  /** Each cinema `scrapers` wires more than once, with the scrapers' kinds. */
  private def wiredTwice(scrapers: Seq[CinemaScraper]): Map[String, Seq[String]] =
    scrapers.groupBy(_.cinema).collect { case (cinema, wired) if wired.sizeIs > 1 => cinema.displayName -> wired.map(_.getClass.getSimpleName) }

  it should "wire at most one scraper per cinema" in {
    val all = catalog(biletyna = "kino-kameralne").byCity.values.flatten.toSeq
    withClue(s"cinemas wired more than once: ${wiredTwice(all)}") { wiredTwice(all) shouldBe empty }
    // The check's own teeth: one cinema wired under a second city is named.
    wiredTwice(all :+ all.head) shouldBe Map(all.head.cinema.displayName -> Seq.fill(2)(all.head.getClass.getSimpleName))
  }

  // Which Polish page lists which venue is data (`models.PolishPages`), not the
  // group a scraper happens to be wired in here: a major city scrapes only its
  // own venues, and a venue outside every major city is scraped under the town
  // or cluster page it is on. Each still comes off its own source.
  it should "file every Polish scraper under the page its cinema is on" in {
    val c = catalog(biletyna = "kino-kameralne")
    for (city, scrapers) <- c.byCity; s <- scrapers if City.forCinema(s.cinema).exists(_.country == Country.Poland) do
      withClue(s"${s.cinema.displayName}: ") { City.forCinema(s.cinema).value shouldBe city }
  }

  it should "scrape a suburb's venue under its own page, not the major city it used to be folded into" in {
    val c = catalog(biletyna = "kino-kameralne")
    c.byCity(pl("warszawa")).map(_.cinema) should (contain (KinoMuranow) and not contain (MultikinoPruszkow))
    c.byCity(pl("pruszkow")).find(_.cinema == MultikinoPruszkow).value shouldBe a [MultikinoClient]
    c.byCity(pageOf(HeliosSiedlce)).find(_.cinema == HeliosSiedlce).value shouldBe a [HeliosClient]
    c.byCity(pageOf(KinoWCKWalcz)).find(_.cinema == KinoWCKWalcz).value shouldBe a [Bilety24OrganizerClient]
    c.byCity(pageOf(KinoGiewont)).find(_.cinema == KinoGiewont).value shouldBe a [BiletynaClient]
  }

  // `UptimeSampling` suppresses these hosts so cinema scrapes don't
  // double-record under their host in the uptime page's "Other" bucket. A
  // scraper that returns an EMPTY set leaks its host into "Other" — exactly the
  // bug this guards. The abstract `CinemaScraper.scrapeHosts` makes the compiler
  // demand the method; this makes the runtime demand it be non-trivial.
  it should "declare a non-empty scrapeHosts for every scraper" in {
    val leaking = catalog(biletyna = "kino-kameralne").all.filter(_.scrapeHosts.isEmpty).map(_.cinema.displayName)
    withClue(s"scrapers with empty scrapeHosts: ${leaking.sorted}") { leaking shouldBe empty }
  }

  // Spot-check the union covers the host shapes that were leaking into "Other":
  // bespoke per-cinema domains, shared national-chain hosts, and the per-venue
  // bilety24 subdomains. A missed client or a re-spelled host fails here.
  it should "cover representative bespoke, shared-chain and per-venue hosts" in {
    val hosts = catalog(biletyna = "kino-kameralne").scrapeHosts
    val expected = Set(
      "kinomuranow.pl", "amok.gliwice.pl", "stacjafalenica.pl",   // bespoke per-cinema
      "www.multikino.pl", "www.cinema-city.pl", "restapi.helios.pl", "www.filmweb.pl", "www.novekino.pl", // shared chains
      "kinoluna.bilety24.pl", "www.bilety24.pl",   // legacy per-venue bilety24 subdomain + migrated organizer host
    )
    withClue(s"missing from catalog.scrapeHosts: ${(expected diff hosts).toSeq.sorted}") {
      (expected diff hosts) shouldBe empty
    }
  }

  // Both chain detail caches refresh on the same 2h beat, and the number is not
  // arbitrary: it has to expire INSIDE the DetailEnrich window (see the invariant
  // below). Cinema City was 6h — exactly the window — so whether a scheduled
  // refresh did any work depended on which timer won.
  it should "cache both chains' detail for 2h" in {
    val built = catalog(biletyna = "kino-kameralne")
    built.poland.heliosDetailTtl shouldBe 2.hours
    built.poland.cinemaCityDetailTtl shouldBe 2.hours
  }

  it should "read a film's Flicks page once for every venue of its market, through the Flicks egress and the shared detail cache" in {
    val egressReads = scala.collection.mutable.Buffer.empty[String]
    val egress      = new clients.tools.ScriptedByUrlHttpFetch(url => { egressReads += url; "<html></html>" })
    val caches      = scala.collection.mutable.Map.empty[String, HttpFetch]
    val built = new CinemaScraperCatalog(
      CinemaEgress.direct(http).copy(flicks = egress), venueClock = models.VenueClock.fixedOn(LocalDate.of(2026, 6, 6)),
      chainDetailCache = (chain, h, ttl) => { if h ne _root_.tools.StoredOnlyFetch then caches(chain) = h; new CachingDetailFetch(h, ttl, maintenance = ForkJoinPool.commonPool()) }, titles = titleNormalizer,
      lastListing = _ => scala.util.Success(Nil), backgroundLoads = CinemaScraperCatalog.OnTheAskingThread)
    val usVenues = built.all.collect { case f: FlicksClient if f.detailGroup == FlicksClient.detailGroupOf(FlicksMarket.UnitedStates) => f }
    usVenues.size should be > 1
    caches.get("flicks") shouldBe Some(egress)
    built.flicksFilmPages should not be egress
    val page = "https://www.flicks.us/movie/minions-3/"
    usVenues.take(2).foreach(_.fetchFilmDetail(page) should not be empty)
    egressReads.toSeq shouldBe Seq(page)
  }

  it should "give the identity agreement the Flicks pages' stored copies only: a page not stored is no request" in {
    val (egressReads, built) = catalogWithRecordedFlicksEgress()
    an[_root_.tools.PageNotStored] should be thrownBy built.flicksStoredPages.get("https://www.flicks.co.uk/movie/minions-3/")
    egressReads shouldBe empty
  }

  it should "register each market's page readers whatever venue is on Flicks, Flicks' reading the stored pages it is handed" in {
    val (egressReads, built) = catalogWithRecordedFlicksEgress()
    val readers = new services.cinemas.common.PageReaders(built.pageReaders(built.flicksStoredPages))
    val ukPage  = "https://www.flicks.co.uk/movie/rose-2023/"
    // no venue at all: the page's market reader still reads it, and only from the store
    val flicks  = readers.market(ukPage).getOrElse(fail("no reader for a Flicks UK page"))
    flicks.detailGroup shouldBe FlicksClient.detailGroupOf(FlicksMarket.UnitedKingdom)
    flicks.fetchFilmDetail(ukPage) shouldBe None // not stored: no detail, and no request
    flicks.landsOnVenueSlot shouldBe true // a market's page is every linking venue's
    built.all.collectFirst { case venue: FlicksClient => venue.sharesPage(ukPage) } shouldBe Some(false) // the market reader's page, no venue client's
    egressReads shouldBe empty
    readers.market("https://www.flicks.us/movie/minions-3/").map(_.detailGroup) shouldBe Some(FlicksClient.detailGroupOf(FlicksMarket.UnitedStates))
    readers.market(services.cinemas.uk.PicturehouseClient.filmUrl(SiteFilmId("12345"))).map(_.detailGroup) shouldBe Some(services.cinemas.uk.PicturehouseClient.DetailGroup)
    readers.market("https://www.grosvenorpicturetheatre.co.uk/film/rose") shouldBe None
  }

  it should "expose only bare lower-case hosts (no scheme, port or path)" in {
    catalog(biletyna = "kino-kameralne").scrapeHosts.foreach { h =>
      withClue(s"malformed host: '$h'") {
        h shouldBe h.toLowerCase(java.util.Locale.ROOT)
        h should not include "/"
        h should not include ":"
      }
    }
  }

  /** Each detail cache the catalogue builds: the chain it is for and how long it keeps a page. */
  private def detailTtlsAsked(): Seq[(String, FiniteDuration)] = {
    val requested = scala.collection.mutable.ListBuffer.empty[(String, FiniteDuration)]
    catalogOver(CinemaEgress.direct(http), chainDetailCache = (chain, h, ttl) => { requested += (chain -> ttl); new CachingDetailFetch(h, ttl, maintenance = ForkJoinPool.commonPool()) })
    requested.toSeq
  }

  /** EVERY chain detail TTL must expire before the refresh window it sits in
   *  front of. Detail is re-fetched once per `FreshnessKind.DetailEnrich` window;
   *  a cache that outlives that window answers the refresh from its own copy, so
   *  the fetch re-parses bytes it already had, produces the identical detail, and
   *  stamps `lastFetchedAt = now` — a refresh that cannot observe a change,
   *  recorded as though it had.
   *
   *  `CachingDetailFetch.DefaultTtl` is pinned this way in its own spec (12h over
   *  a 6h window was exactly that bug). The CHAIN TTLs are set here instead, and
   *  were never covered: Cinema City sat at 6h, EQUAL to the window, which is the
   *  same defect decided by a race rather than by arithmetic. */
  it should "give every chain a detail TTL that expires inside the refresh window" in {
    val window = Freshness.ttlFor(FreshnessKind.DetailEnrich)
      .getOrElse(fail("DetailEnrich lost its TTL; the chain detail TTLs are defined against it"))
    val requested = detailTtlsAsked()

    requested should not be empty
    val tooLong = requested.filter { case (_, ttl) => ttl >= window }
    withClue(s"these chain detail caches outlive the $window refresh window, so a scheduled " +
      s"refresh is answered from cache: ${tooLong.mkString(", ")} — ") {
      tooLong shouldBe empty
    }
  }

  it should "never let two chains with different detail TTLs share one cache" in {
    val requested = detailTtlsAsked()

    requested.size should be > 1
    withClue(s"chains built: ${requested.mkString(", ")} — ") {
      requested.groupBy(_._1).foreach { case (chain, entries) =>
        withClue(s"chain '$chain' asked for ${entries.size} different TTLs: ") {
          entries.map(_._2).distinct should have size 1
        }
      }
    }
  }

  // The EnrichDetails handler looks an enricher up BY `detailGroup` and writes the
  // fetched detail to THAT enricher's `detailTarget`. Two standalone venues sharing a
  // group therefore collapse to whichever the map kept last, and every other venue's
  // film detail lands on that one cinema's slot: every bilety24-hosted film grew a
  // phantom "Janosik" (Żywiec) cinema, in some arrival orders and not others — found by
  // HardClusterConvergenceIntegrationSpec as a Bałtyk (Rybnik) listing. A group whose
  // page is the same at every venue (`pagesSharedAcrossVenues`, Flicks' market-wide one)
  // is the exception the handler is built for: its read lands on every slot naming the
  // page, never on the held enricher's own venue (EnrichDetailsWorkSpec).
  it should "never let two detail enrichers that write to different targets share a detail group" in {
    val clashes = catalog().all.flatMap(_.filmPageReader)
      .groupBy(_.detailGroup).toSeq.sortBy(_._1)
      .collect { case (group, enrichers) if enrichers.map(_.detailTarget).distinct.size > 1 && !enrichers.forall(_.pagesSharedAcrossVenues) =>
        s"$group -> ${enrichers.map(_.detailTarget.displayName).distinct.sorted.take(4).mkString(", ")}" }
    clashes shouldBe empty
  }

  // Identity takes #1269: 541ae392ef put a fallback chain in front of KinoSfinksClient, the worker found its page readers
  // by type, and the chain was none, so every Sfinks listing lost the director, year and running time its pages state.
  // Every venue of every roster: its scraper names the reader of its film pages exactly when a client it is built
  // from reads them -- whatever wraps that client.
  it should "name every venue's film-page reader exactly when a client it is built from reads that venue's pages" in {
    val dropped = catalog().all.flatMap { scraper =>
      val inside = clients.tools.WrappedScrapers.ownPageReaders(scraper)
      Option.when(scraper.filmPageReader.forall(pages => !inside.exists(_ eq pages)) && (inside.nonEmpty || scraper.filmPageReader.nonEmpty))(
        s"${scraper.cinema.displayName} (${scraper.getClass.getSimpleName}): reads ${inside.map(_.getClass.getSimpleName).mkString(", ")}, " +
          s"names ${scraper.filmPageReader.map(_.getClass.getSimpleName)}")
    }
    dropped shouldBe empty
  }

  // Eight more, 2026-12-05: three Savoy venues whose WhatsOn page has no Events literal (`SavoyFilmBlocksSpec`), Storyhouse Chester and
  // Tyneside Cinema on Spektrix (`SpektrixClientSpec`), David Lean Croydon and the Savoy Monmouth on Ticketsolve (`TicketsolveClientSpec`)
  // and the Ritz Burnham-on-Sea on the S&B Jacro multisite (`JacroSiteClientSpec`).
  it should "read the Savoy, Spektrix, Ticketsolve and S&B venues of the 2026-12-05 sweep off their own box offices" in {
    val all = catalog().all
    def scraperOf(venue: String) = all.filter(_.cinema == UkRoster(venue)) match {
      case Seq(only) => only
      case other     => fail(s"$venue has ${other.size} scrapers")
    }
    Seq("KinemaInTheWoods", "CannockCinema", "MovieStarrCanveyIsland").foreach(venue => scraperOf(venue) shouldBe a [SavoyClient])
    Seq("StoryhouseChester", "TynesideNewcastle").foreach(venue => scraperOf(venue) shouldBe a [SpektrixClient])
    Seq("DavidLeanCinemaCroydon", "SavoyTheatreMonmouth").foreach(venue => scraperOf(venue) shouldBe a [TicketsolveClient])
    scraperOf("RitzBurnhamOnSea").sourceUrl.value shouldBe "https://sandbcinemas.co.uk/burnham/"
    scraperOf("TynesideNewcastle").sourceKey.value should include ("tynesidecinema")
    Seq("KinemaInTheWoods", "CannockCinema", "MovieStarrCanveyIsland", "StoryhouseChester", "TynesideNewcastle", "DavidLeanCinemaCroydon",
      "SavoyTheatreMonmouth", "RitzBurnhamOnSea").foreach(venue => scraperOf(venue).awaitingSource shouldBe false)
  }
}
