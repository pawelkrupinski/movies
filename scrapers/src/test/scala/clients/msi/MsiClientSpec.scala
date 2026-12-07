package clients.msi

import models._
import org.scalatest.prop.TableDrivenPropertyChecks
import clients.tools.{FailingHttpFetch, FakeHttpFetch, RequestLogHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.OptionValues
import tools.HttpStatusException
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.MsiClient
import services.cinemas.common.ScrapeHorizon

import java.time.{LocalDate, LocalDateTime}
import scala.collection.concurrent.TrieMap

/** One spec for every cinema on the shared MSI ticketing platform. Each row
 *  replays that venue's recorded `<base>/MSI/mvc/pl?sort=Name&date=2026-06`
 *  month page through `MsiClient` and pins a concrete screening, proving the
 *  one generic client serves all of them off nothing but a base URL.
 *
 *  `today` is pinned into June 2026 so the client fetches the recorded June
 *  fixture and then attempts July 2026 — which has no fixture, so the
 *  `FileNotFoundException` is swallowed and treated as an empty month (the same
 *  contract `RealHttpFetch` gives for a month with no screenings).
 *
 *  The four municipal venues (GOK Tychowo, MOK Nowa Ruda, Kino Warszawa
 *  Przeworsk, Kino Powiśle Sztum) were previously scraped from Filmweb, whose
 *  API had silently gone empty for them — every poll returned `[]` and the
 *  cinema showed zero showtimes. These fixtures are the proof the data is real
 *  and reachable on each venue's own MSI portal. */
class MsiClientSpec
    extends AnyFlatSpec
    with Matchers
    with OptionValues
    with TableDrivenPropertyChecks {

  // (label, fixtureDirectory, baseUrl, cinema, today, pinned title substring (lower-cased), pinned showtime)
  private val venues = Table(
    ("label", "dir", "baseUrl", "cinema", "today", "title", "when"),
    ("Cinema1 Gdańsk", "cinema1", "https://bilety.cinemaone.pl",
      Cinema1Gdansk: Cinema, LocalDate.of(2026, 6, 7), "90.", LocalDateTime.of(2026, 6, 9, 19, 0)),
    ("Kino GOK Tychowo", "kino-gok", "https://bilety.goktychowo.pl",
      KinoGOK, LocalDate.of(2026, 6, 9), "toy story 5", LocalDateTime.of(2026, 6, 19, 15, 0)),
    ("Kino MOK Nowa Ruda", "kino-mok-nowa-ruda", "https://bilety.nowaruda.pl",
      KinoMOKNowaRuda, LocalDate.of(2026, 6, 9), "straszny film", LocalDateTime.of(2026, 6, 12, 19, 0)),
    ("Kino Warszawa Przeworsk", "kino-warszawa-przeworsk", "https://bilety-kino.przeworsk.um.gov.pl",
      KinoWarszawa, LocalDate.of(2026, 6, 9), "drzewo magii", LocalDateTime.of(2026, 6, 12, 18, 0)),
    ("Kino Powiśle Sztum", "kino-powisle-sztum", "https://kinosztumbilety.pl",
      KinoPowisle, LocalDate.of(2026, 6, 9), "dobra siostra", LocalDateTime.of(2026, 6, 19, 18, 0)),
    ("Kino Centrum Skarżysko", "kino-centrum-skarzysko", "https://bilet-mck.skarzysko.pl",
      KinoCentrumSkarzyskoKamienna, LocalDate.of(2026, 6, 10), "łowczynie demonów", LocalDateTime.of(2026, 6, 12, 16, 15)),
    ("Nowe Kino Warszawa (Gostynin)", "nowe-kino-warszawa", "http://bilety.mck-gostynin.pl",
      KinoNoweKinoWarszawa, LocalDate.of(2026, 6, 10), "łowczynie demonów", LocalDateTime.of(2026, 6, 12, 17, 0)),
    // Kino ODEON (Sochaczew) runs on an Eurobilet backend that serves the
    // identical MSI month page — so the generic client reaches it off a base URL
    // too. Previously scraped from Filmweb, which had silently gone empty.
    ("Kino ODEON (Sochaczew)", "kino-odeon", "https://kinoodeon.eurobilet.pl",
      KinoODEON, LocalDate.of(2026, 6, 8), "drzewo magii", LocalDateTime.of(2026, 6, 11, 10, 25)),
    // Planet Cinema Oświęcim was previously scraped from Filmweb; its own MSI
    // portal carries the full month (the fixtures live in the 08-06-2026 corpus,
    // both months present, so today=2026-06-08 fetches June + July).
    ("Planet Cinema Oświęcim", "08-06-2026", "https://oswiecim.planetcinema.pl",
      KinoPlanetCinema, LocalDate.of(2026, 6, 8), "backrooms", LocalDateTime.of(2026, 6, 19, 18, 15)),
    // Planet Cinema Zabrze and Planet Cinema Zawiercie run the identical
    // city-subdomain MSI portal as the sibling Oświęcim venue — a pure
    // catalog-wiring addition, no bespoke client.
    ("Planet Cinema Zabrze", "planet-cinema-zabrze", "https://zabrze.planetcinema.pl",
      KinoPlanetCinemaZabrze, LocalDate.of(2026, 9, 23), "lalka", LocalDateTime.of(2026, 9, 30, 10, 30)),
    ("Planet Cinema Zawiercie", "planet-cinema-zawiercie", "https://zawiercie.planetcinema.pl",
      KinoPlanetCinemaZawiercie, LocalDate.of(2026, 9, 23), "lalka", LocalDateTime.of(2026, 9, 30, 17, 0)),
    // Ełk moved off Filmweb onto its own branch portal, like its siblings.
    ("Planet Cinema Ełk", "planet-cinema-elk", "https://elk.planetcinema.pl",
      KinoPlanetCinemaElk, LocalDate.of(2026, 9, 23), "lalka", LocalDateTime.of(2026, 9, 30, 13, 50)),
    // Kino MOK Międzyrzecz (2026-09-23 nearby-towns sweep, Gorzów Wielkopolski
    // catchment) — the venue's own WordPress "The Events Calendar" listing is
    // decorative; the real programme AND ticketing both live on this MSI portal.
    ("Kino MOK Międzyrzecz", "kino-mok-miedzyrzecz", "https://bilety.mokmiedzyrzecz.pl",
      KinoMOKMiedzyrzecz, LocalDate.of(2026, 9, 23), "marsupilami", LocalDateTime.of(2026, 9, 25, 14, 0)),
    // Kino Manhattan (MGOK Janikowo) — 2026-09-23 lead sweep. today is pinned
    // into October since September carries no films (the client still walks
    // it first and finds nothing, per the fixture directory below).
    ("Kino Manhattan (Janikowo)", "kino-manhattan-janikowo", "http://bilety.mgok.janikowo.com.pl",
      KinoManhattanJanikowo, LocalDate.of(2026, 10, 1), "100 dni: misja zeus", LocalDateTime.of(2026, 10, 2, 16, 15)),
    // Ale! Kino (Libiąskie Centrum Kultury) — same sweep.
    ("Ale! Kino (Libiąż)", "ale-kino-libiaz", "https://biletylck.libiaz.pl",
      KinoAleKinoLibiaz, LocalDate.of(2026, 9, 23), "100 dni: misja zeus", LocalDateTime.of(2026, 9, 25, 17, 0)),
    // Kino Wolność (SAPiK Szczecinek) — same sweep; runs the third "media
    // object" MSI skin (see MsiScraper), the whole reason it's pinned here.
    ("Kino Wolność (Szczecinek)", "kino-wolnosc-szczecinek", "https://bilety.sapik.pl",
      KinoWolnoscSzczecinek, LocalDate.of(2026, 9, 23), "psi patrol i dinozaury", LocalDateTime.of(2026, 9, 25, 16, 0)),
    // Stopiak Cinema (Nowy Targ) — its own site links bilety.stopiakcinema.pl for
    // booking, a standard MSI portal at the default /MSI/mvc/pl path, so it reuses
    // this client rather than a bespoke own-site parser (2026-09-23 nearby-towns
    // sweep, assigned to Zakopane's catchment).
    ("Stopiak Cinema", "kino-stopiak", "https://bilety.stopiakcinema.pl",
      KinoStopiak, LocalDate.of(2026, 9, 23), "100 dni", LocalDateTime.of(2026, 9, 23, 18, 15))
  )

  forAll(venues) { (label, directory, baseUrl, cinema, today, titleSub, when) =>
    lazy val movies =
      new MsiClient(new FakeHttpFetch(directory), baseUrl, cinema, today = today).fetch()

    it should s"return a non-empty, single-cinema film list — $label" in {
      movies should not be empty
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      all(movies.map(_.showtimes)) should not be empty
    }

    it should s"pin a concrete screening — $label" in {
      val film = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains(titleSub)).value
      film.showtimes.map(_.dateTime) should contain(when)
    }
  }

  // A TOTAL portal outage — every month fetch fails — must PROPAGATE the failure
  // (so the scrape surfaces red on /uptime), not swallow it into an empty list
  // (white, indistinguishable from a genuinely film-dormant venue). Kino Centrum
  // Skarżysko-Kamienna went white on 2026-07-11 when bilet-mck.skarzysko.pl
  // returned HTTP 503 to every month fetch and the old swallow painted it as a
  // dormant "0 showtimes". The existing per-venue rows above prove the flip side:
  // a PARTIAL failure (June fixture present, July missing → FileNotFoundException)
  // still yields the reachable month, so this guard doesn't over-propagate.
  it should "propagate a fetch failure when EVERY month fetch fails (red not white)" in {
    val client = new MsiClient(new FailingHttpFetch(503), "https://bilet-mck.skarzysko.pl",
      KinoCentrumSkarzyskoKamienna, today = LocalDate.of(2026, 7, 11))
    intercept[HttpStatusException](client.fetch()).code shouldBe 503
  }

  // `fetchUnfiltered` used to fetch exactly `YearMonth.from(today)` and
  // `.plusMonths(1)` — a hard-coded two-month horizon cap across all ~12 MSI
  // venues, which `ScrapeHorizon` ("we want ALL future screenings", MaxDays=730)
  // forbids. Measured on 2026-07-31 it hid no films, purely by luck: every
  // out-of-window title happened to be a concert or stand-up. It walks forward a
  // month at a time now, stopping only after `MaxEmptyMonths` consecutive empty
  // months. Serving the recorded month page ONLY at today+2 is the direct
  // fail-before/pass-after: the old client never requested that month.
  it should "reach a programme that starts beyond the old two-month window" in {
    val movies = new MsiClient(new OnlyMonthHttpFetch("2026-08", "cinema1"),
      "https://bilety.cinemaone.pl", Cinema1Gdansk, today = LocalDate.of(2026, 6, 7)).fetch()
    // Finding ANY film is the whole assertion: this fetch answers only
    // `date=2026-08`, so a client that stops at today+1 sees two empty bodies and
    // returns nothing. (The showtimes keep the recorded page's own June dates —
    // MSI month pages carry full dates, and `parseMonthWithYear`'s month is used
    // only to infer a year for day-only rows. The month asked for is what matters
    // here, not the dates that come back.)
    movies should not be empty
    movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).exists(_.contains("backrooms")) shouldBe true
  }

  it should "stop walking once MaxEmptyMonths consecutive months are empty" in {
    // The bound must stay cheap: a dormant venue costs MaxEmptyMonths requests,
    // not the two years ScrapeHorizon permits.
    val counting = new CountingHttpFetch
    new MsiClient(counting, "https://bilety.cinemaone.pl", Cinema1Gdansk,
      today = LocalDate.of(2026, 6, 7)).fetch()
    counting.requests shouldBe ScrapeHorizon.MaxEmptyMonths
  }

  // Both format cases read the same recorded Cinema1 month pages.
  private lazy val cinema1 =
    new MsiClient(new FakeHttpFetch("cinema1"), "https://bilety.cinemaone.pl",
      Cinema1Gdansk, today = LocalDate.of(2026, 6, 7)).fetch()

  it should "strip MSI format suffixes and sentence-case titles" in {
    // Raw title in the cinema1 fixture: "BACKROOMS. BEZ WYJŚCIA (2D NAPISY)"
    val movies = cinema1
    val found = movies.find(_.movie.title.startsWith("Backrooms")).value
    found.movie.title should not include "(2D"
    found.movie.title should not include "(3D"
  }

  it should "lift the MSI title's buried format/version into Showtime.format" in {
    // Raw cinema1 title "BACKROOMS. BEZ WYJŚCIA (2D NAPISY)" — the cleaned title
    // collapses the variants, while the version is recovered as format tokens.
    val movies = cinema1
    val backrooms = movies.find(_.movie.title.startsWith("Backrooms")).value
    backrooms.movie.title should not include "NAPISY"
    all(backrooms.showtimes.map(_.format)) shouldBe List("2D", "NAP")
  }

  // RCK Kołobrzeg (Kino Wybrzeże) runs the same MSI portal but with two quirks
  // that silently zeroed the venue: the title heading is `h3`, not `h2`, and a
  // constant `-KINO WYBRZEŻE` venue label is appended to every title — with the
  // screening's format word (NAPISY/DUBBING) buried just before it. Before the
  // tag-agnostic title selector + `titleSuffix` strip, every poll returned an
  // empty list (white on /uptime) even though the portal carries a full month.
  it should "scrape RCK Kołobrzeg (h3 titles + a trailing venue-label suffix)" in {
    // Fetched over plain HTTP: RCK's TLS certificate expired 2026-07-18 (see the
    // `baseUrl` note on MsiClient), so the catalog wires the http:// scheme.
    val movies = new MsiClient(new FakeHttpFetch("kino-wybrzeze"), "http://bilety.rck.kolobrzeg.pl",
      KinoWybrzeze, today = LocalDate.of(2026, 6, 12), titleSuffix = Some("KINO WYBRZEŻE")).fetch()
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoWybrzeze)
    // The "-KINO WYBRZEŻE" suffix is stripped from every cleaned title.
    all(movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))) should not include "wybrzeże"
    // A concrete dubbed screening, with its buried format word recovered.
    val toyStory = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("toy story 5")).value
    toyStory.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 20, 15, 0))
    toyStory.showtimes.map(_.format).head shouldBe List("DUB")
    // The portal's booking hrefs are root-relative, so `abs:href` resolves them
    // against `baseUrl` — the scheme we fetch on is the scheme users are sent to.
    toyStory.showtimes.flatMap(_.bookingUrl).head should startWith("http://bilety.rck.kolobrzeg.pl/MSI/Default.aspx?")
    // A subtitled screening keeps its NAP token.
    val zawodowcy = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT) == "zawodowcy").value
    zawodowcy.showtimes.map(_.format).head shouldBe List("NAP")
  }

  // The "timeline" skin: Kino Kijów's date-sorted page before its 2026-11-19 re-skin, as the 2026-06-08 corpus
  // recorded it — one block a screening, the date in the block's `span.cd-date`, the title after the h2's hidden
  // "08 cze 10:45 - " lead-in.
  it should "read the timeline skin (Kino Kijów's date-sorted page until 2026-11)" in {
    val movies = new MsiClient(new FakeHttpFetch("08-06-2026"), "https://kupbilet.kijow.pl", KinoKijow,
      today = LocalDate.of(2026, 6, 8), monthOrder = MsiClient.MonthOrder.ByDate).fetch()
    val drzewo = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT) == "drzewo magii").value
    drzewo.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 8, 10, 45))
    drzewo.showtimes.map(_.format).head shouldBe List("2D", "DUB")
    drzewo.showtimes.flatMap(_.bookingUrl).head should startWith("https://kupbilet.kijow.pl/MSI/Default.aspx?event_id=")
  }

  it should "honour a non-default mvcPath (Kino Planeta serves the page at /Rezerwacja/mvc/pl)" in {
    val movies = new MsiClient(new FakeHttpFetch("kino-planeta"), "https://rezerwacja.planetabrzesko.pl",
      KinoPlaneta, today = LocalDate.of(2026, 6, 10), mvcPath = "/Rezerwacja/mvc/pl").fetch()
    movies should not be empty
    val film = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("drzewo magii")).value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 11, 13, 50))
  }

  // Kino Millenium Tarnów runs the same MSI software under a "CSM" brand, with
  // the month page at /Kino/mvc/pl (the booking links are /Kino/Default.aspx).
  // Previously scraped from Filmweb; the generic client reaches it off the base
  // URL + mvcPath. Fixtures live in the 08-06-2026 corpus (both months present).
  it should "scrape Kino Millenium Tarnów (CSM brand, /Kino/mvc/pl)" in {
    val movies = new MsiClient(new FakeHttpFetch("08-06-2026"), "https://bilety.csm.tarnow.pl",
      KinoMillenium, today = LocalDate.of(2026, 6, 8), mvcPath = "/Kino/mvc/pl").fetch()
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoMillenium)
    val film = movies.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("backrooms")).value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 19, 20, 0))
  }

  // bilety.mok.com.pl hosts two cinemas (Chemik + Twierdza) on one MSI portal,
  // disambiguating by prefixing every title with "Chemik - " / "TWIERDZA - ".
  // `titlePrefix` splits that one feed into a per-cinema scraper: each instance
  // keeps only its own prefixed titles and strips the prefix. today=2026-06-08
  // mirrors prod — the June page is empty, the July page carries the screenings.
  private val mokFetched = TrieMap.empty[(Cinema, String), Seq[CinemaMovie]]
  private def mokKedzierzyn(cinema: Cinema, prefix: String) =
    mokFetched.getOrElseUpdate((cinema, prefix),
      new MsiClient(new FakeHttpFetch("kino-mok-kedzierzyn"), "https://bilety.mok.com.pl",
        cinema, today = LocalDate.of(2026, 6, 8), titlePrefix = Some(prefix)).fetch())

  it should "split the shared MOK portal into Chemik's own feed via titlePrefix" in {
    val movies = mokKedzierzyn(KinoChemik, "Chemik")
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoChemik)
    val titles = movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))
    // A Chemik-only film is present; a Twierdza-only film ("Zawodowcy") is not.
    titles.exists(_.contains("mandalorian and grogu")) shouldBe true
    titles.exists(_.contains("zawodowcy")) shouldBe false
    // The venue prefix is stripped from the cleaned titles.
    all(movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))) should not include "chemik -"
  }

  it should "split the shared MOK portal into Twierdza's own feed via titlePrefix" in {
    val movies = mokKedzierzyn(KinoTwierdza, "TWIERDZA")
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoTwierdza)
    val titles = movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))
    // A Twierdza-only film is present; a Chemik-only film is not.
    titles.exists(_.contains("zawodowcy")) shouldBe true
    titles.exists(_.contains("mandalorian and grogu")) shouldBe false
    all(movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))) should not include "twierdza -"
  }

  it should "give the two MOK venues overlapping films but distinct cinema tags" in {
    // "Toy Story 5" screens at both halls — the split is by venue prefix, not by
    // film, so the shared title must surface under BOTH cinemas, tagged apart.
    val chemik   = mokKedzierzyn(KinoChemik, "Chemik")
    val twierdza = mokKedzierzyn(KinoTwierdza, "TWIERDZA")
    chemik.exists(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("toy story 5")) shouldBe true
    twierdza.exists(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("toy story 5")) shouldBe true
  }

  // The portal does NOT spell that separator consistently, and drifting on it is
  // invisible from the outside: the fetch keeps succeeding, only the prefix match
  // stops. Captured live on 2026-08-15, after Chemik went white for three scrapes
  // running while Twierdza stayed green on the very same page — Chemik's rows had
  // become "Chemik-Flavia de Luce" (no spaces around the dash) and, on two of
  // them, ".Chemik-.Psi Patrol i dinozaury" (a stray dot on either side), while
  // TWIERDZA kept the spaced form.
  private def mokTightPrefix(cinema: Cinema, prefix: String) =
    new MsiClient(new FakeHttpFetch("kino-mok-kedzierzyn-tight-prefix"), "https://bilety.mok.com.pl",
      cinema, today = LocalDate.of(2026, 8, 15), titlePrefix = Some(prefix)).fetch()

  it should "keep Chemik's feed when the portal drops the spaces around the venue dash" in {
    val movies = mokTightPrefix(KinoChemik, "Chemik")
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoChemik)
    val titles = movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))
    titles.exists(_.contains("flavia de luce")) shouldBe true
    // The stray dots are separator noise, not title text.
    titles should contain("psi patrol i dinozaury")
    titles.exists(_.startsWith(".")) shouldBe false
    // A Twierdza-only film stays out of Chemik's feed.
    titles.exists(_.contains("buntownik")) shouldBe false
  }

  it should "still read Twierdza's spaced prefix off the same tightened portal" in {
    val movies = mokTightPrefix(KinoTwierdza, "TWIERDZA")
    movies should not be empty
    val titles = movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))
    titles.exists(_.contains("buntownik")) shouldBe true
    titles.exists(_.contains("flavia de luce")) shouldBe false
  }

  /** Serves the `recorded` fixture's month page ONLY when the request asks for
   *  `month`, and an empty body for every other month — so a client that never
   *  requests `month` finds nothing at all. Real recorded bytes, re-labelled: the
   *  fixture's own `date=` is substituted in so `FakeHttpFetch` still resolves it. */
  private class OnlyMonthHttpFetch(month: String, recorded: String) extends tools.GetOnlyHttpFetch {
    private val fixture = new FakeHttpFetch(recorded)
    override def get(url: String): String =
      if (url.contains(s"date=$month")) fixture.get(url.replaceAll("date=[0-9]{4}-[0-9]{2}", "date=2026-06"))
      else ""
  }

  /** Every month is reachable but empty — counts how far the month walk goes. */
  private class CountingHttpFetch extends tools.GetOnlyHttpFetch {
    var requests = 0
    override def get(url: String): String = { requests += 1; "" }
  }

  // Java's `\w` is ASCII-only, and "paź" is the one Polish month abbreviation
  // with a diacritic — so October rows never matched the date pattern and every
  // October screening was dropped, at every MSI venue. Nothing pointed at it
  // because the other eleven months parse fine, and until the month walk landed
  // October was rarely even requested.
  it should "read an October date, whose Polish abbreviation carries a diacritic" in {
    val page =
      """<div class="movies-movie__single">
        |<div class="movies-movie__single__title" title="Jakiś film"></div>
        |<div class="movies-movie__single__options d-none"><ul class="movies-movie__single__options__hours">
        |<a href="/MSI/Default.aspx?event_id=1">14 paź 18:30</a></ul></div></div>""".stripMargin
    val onlyOctober = new ScriptedByUrlHttpFetch(url => if (url.contains("date=2026-10")) page else "")

    val showtimes = new MsiClient(onlyOctober, "https://bilety.cinemaone.pl", Cinema1Gdansk,
      today = LocalDate.of(2026, 10, 1)).fetch().flatMap(_.showtimes)

    showtimes.map(_.dateTime.toLocalDate) shouldBe Seq(LocalDate.of(2026, 10, 14))
  }

  // Kino Górnik (Łęczyca) types the version and then the distributor after a
  // comma — "Avengers: Koniec gry 2D Dubbing, Dys. Disney", "Luna i rozgadana
  // świnka 2D Dubbing, Kino Świat", with typos ("Zapopmniana wyspa-2D  dubbind,
  // dystybutor") — so no title resolved. Captured 2026-09-27 from the live portal.
  "MsiClient (Kino Górnik Łęczyca)" should "drop the distributor tail and read the version it follows" in {
    val leczyca = new MsiClient(new FakeHttpFetch("filmweb-only-switch"), "https://kinogornik.eurobilet.pl",
      KinoGornikLeczyca, today = LocalDate.of(2026, 9, 27)).fetch()
    val titles = leczyca.map(_.movie.title)
    titles should contain allOf ("Avengers: koniec gry", "Luna i rozgadana świnka", "Lalka", "Zapopmniana wyspa",
      "Dzień dziecka księdza jana kaczkowskiego", "Resident evil")
    all (titles) should (not include "," and not include "2d")
    leczyca.find(_.movie.title == "Avengers: koniec gry").value.showtimes.map(_.format).distinct shouldBe Seq(List("2D", "DUB"))
    leczyca.find(_.movie.title == "Zapopmniana wyspa").value.showtimes.map(_.format).distinct shouldBe Seq(List("2D", "DUB"))
    leczyca.find(_.movie.title == "Lalka").value.showtimes.map(_.format).distinct shouldBe Seq(List("2D"))
  }

  // Captured 2026-10-12 (`WriteKinoGornik`): "Baranek Shaun i kudłata bestia 2D Dubb. Kino Świat" — the abbreviated
  // version's full stop where the comma usually is, which the recording of run 38251516862 searched whole.
  it should "drop a distributor tail behind an abbreviated version's full stop" in {
    val leczyca = new MsiClient(new FakeHttpFetch("kino-gornik-leczyca"), "https://kinogornik.eurobilet.pl",
      KinoGornikLeczyca, today = LocalDate.of(2026, 10, 12)).fetch()
    val baranek = leczyca.find(_.movie.title.startsWith("Baranek")).value
    baranek.movie.title shouldBe "Baranek shaun i kudłata bestia"
    baranek.showtimes.map(_.format).distinct shouldBe Seq(List("2D", "DUB"))
    all (leczyca.map(_.movie.title)) should (not include "Kino świat" and not include "2d")
  }

  // Every MSI month page embeds a `RepertoireEvents` array whose entries carry a
  // `PosterId` (served by the portal's own `ImageData.ashx`) and a `Description`
  // — the poster and synopsis identity resolution votes on. The scraper used to
  // mine only the director/year/runtime out of the Description and emitted no
  // poster and no synopsis. MSI has no per-film page (the "Więcej" link opens a
  // modal fed by a session-bound AJAX POST), so `filmUrl` stays None.
  private lazy val miedzyrzecz =
    new MsiClient(new FakeHttpFetch("kino-mok-miedzyrzecz"), "https://bilety.mokmiedzyrzecz.pl",
      KinoMOKMiedzyrzecz, today = LocalDate.of(2026, 9, 23)).fetch()

  private def miedzyrzeczFilm(prefix: String): CinemaMovie =
    miedzyrzecz.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).startsWith(prefix)).value

  "MsiClient (poster + synopsis)" should "lift the poster and the full Description off the month page" in {
    val fiveHundredMiles = miedzyrzeczFilm("500 mil")
    fiveHundredMiles.posterUrl.value shouldBe "https://bilety.mokmiedzyrzecz.pl/MSI/ImageData.ashx?id=138&mode=thumb"
    fiveHundredMiles.synopsis.value shouldBe
      "Dwaj bracia uciekają z domu w Anglii, by dotrzeć do swojego dawno niewidzianego dziadka mieszkającego na zachodnim wybrzeżu Irlandii."
    fiveHundredMiles.filmUrl shouldBe None
  }

  // The month page cuts a long Description at ~300 characters and appends
  // "..." — a half-sentence that, being the cinema's own blurb, would outrank
  // TMDB's whole one on display. Dropped, like Kino Łuków's cut blurbs; the
  // poster stays.
  it should "drop a Description the portal cut short, keeping the poster" in {
    val lalka = miedzyrzeczFilm("lalka")
    lalka.posterUrl.value shouldBe "https://bilety.mokmiedzyrzecz.pl/MSI/ImageData.ashx?id=129&mode=thumb"
    lalka.synopsis shouldBe None
  }

  // A cut Description still names the film's people in its first ~300 characters — evidence the identity
  // resolver reads — so it is kept apart from the synopsis, for matching only, without the cut's "...".
  it should "keep a cut Description as the matching-only excerpt, and a whole one only as the synopsis" in {
    val excerpt = miedzyrzeczFilm("lalka").synopsisExcerpt.value
    excerpt should startWith("Dzieło Bolesława Prusa od blisko 140 lat")
    excerpt should endWith("gdzie pośród")
    miedzyrzeczFilm("500 mil").synopsisExcerpt shouldBe None
  }

  it should "give no poster to an event whose PosterId is 0" in {
    miedzyrzeczFilm("pani domu").posterUrl shouldBe None
  }

  // The "media object" skin (bilety.sapik.pl) renders no poster <img> per film —
  // only the modal's Handlebars template names the `ImageData.ashx` route — so
  // the poster is built from the entry's PosterId, not read off the markup.
  it should "build the poster from PosterId on a skin that renders no poster img" in {
    val psiPatrol = new MsiClient(new FakeHttpFetch("kino-wolnosc-szczecinek"), "https://bilety.sapik.pl",
      KinoWolnoscSzczecinek, today = LocalDate.of(2026, 9, 23)).fetch()
      .find(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains("psi patrol i dinozaury")).value
    psiPatrol.posterUrl.value shouldBe "https://bilety.sapik.pl/MSI/ImageData.ashx?id=1104&mode=thumb"
    psiPatrol.synopsis.value should startWith("Podczas burzy statek Psiego Patrolu")
  }

  // A non-default route prefix (Kino Millenium Tarnów serves /Kino/mvc/pl) serves
  // its images under the same prefix — read off the page, not assumed to be /MSI/.
  it should "serve the poster under the portal's own route prefix" in {
    val movies = new MsiClient(new FakeHttpFetch("08-06-2026"), "https://bilety.csm.tarnow.pl",
      KinoMillenium, today = LocalDate.of(2026, 6, 8), mvcPath = "/Kino/mvc/pl").fetch()
    movies.flatMap(_.posterUrl) should not be empty
    all(movies.flatMap(_.posterUrl)) should startWith("https://bilety.csm.tarnow.pl/Kino/ImageData.ashx?id=")
  }

  // GOK Tychowo sells Laurent Baffie's stage comedy "Bonobo" through its film
  // portal under the bare title, which the identity model took for the 2014 UK
  // film. The title says nothing; the portal's own event-labels feed
  // (`Repertoire/GetShortEventsWithFilters`, the data behind its filter panel)
  // files it under "Spektakl Teatralny". Recorded 2026-10-13 from the live portal.
  private lazy val tychowo =
    new MsiClient(new FakeHttpFetch("kino-gok-stage"), "https://bilety.goktychowo.pl",
      KinoGOK, today = LocalDate.of(2026, 10, 13)).fetch()

  "MsiClient (event labels)" should "drop an event the portal files under a stage category" in {
    tychowo.map(_.movie.title).sorted shouldBe Seq("Lalka", "Luna i rozgadana świnka")
  }

  // Labels as the live portals spelled them on 2026-10-13. A broadcast the box
  // office files as a concert (Sztum's "RETRANSMISJA ANDRE RIEU…" under
  // "koncert") is screened cinema and stays, as the broadcast veto keeps it
  // everywhere else; "Opera" names no stage word, since that is how the
  // portals file Met transmissions too.
  it should "read a stage category, but keep a screened broadcast filed as a concert" in {
    MsiClient.isStagedEvent(Seq("koncert", "koncert"), "RETRANSMISJA ANDRE RIEU. NIECH ŻYJE MAASTRICHT") shouldBe false
    MsiClient.isStagedEvent(Seq("Opera", "opera"), "OPERA-SAMSON I DALILA") shouldBe false
    MsiClient.isStagedEvent(Seq("Spektakl Teatralny", "Spektakl Teatralny"), "Bonobo") shouldBe true
    MsiClient.isStagedEvent(Seq("Spekatakl teatrlany na scenie Kinotetaru ", "Spektakl teatralny"), "TAM, GDZIE TY") shouldBe true
    MsiClient.isStagedEvent(Seq("Teatr", "Akcja"), "DWIE POŁÓWKI POMARAŃCZY") shouldBe true
    MsiClient.isStagedEvent(Seq("", "Stand Up"), "Chemik - Stand - up Rafała Rutkowskiego") shouldBe true
    MsiClient.isStagedEvent(Seq("MARATON FILMOWY", "Horror"), "FILM: OPI") shouldBe false
    MsiClient.isStagedEvent(Seq("", "Dramat"), "Lalka") shouldBe false
  }

  // Max Kino's older skin answers the labels route with an HTML page: no labels,
  // so every listing stays — the scrape before labels — rather than the scrape failing.
  it should "keep every listing when the labels feed is not JSON" in {
    val recorded = new FakeHttpFetch("kino-gok-stage")
    val htmlLabels = new ScriptedByUrlHttpFetch(url =>
        if (url.endsWith("/Repertoire/GetShortEventsWithFilters")) "<html><body>Repertuar</body></html>" else recorded.get(url))
    new MsiClient(htmlLabels, "https://bilety.goktychowo.pl", KinoGOK, today = LocalDate.of(2026, 10, 13))
      .fetch().map(_.movie.title).sorted shouldBe Seq("Bonobo", "Lalka", "Luna i rozgadana świnka")
  }

  // The older list-group skin (Max Kino, Kino Słońce) has no filter panel, so no labels
  // feed: its route 302s to `SessionExpired.aspx`, ASP.NET's error page (checked live
  // 2026-11-12, cookies or not). A portal whose month page names no feed is not asked
  // for one — asking cost a request and an INFO line on every scrape, 48 a day.
  it should "not ask for labels a portal's month page names no feed for" in {
    val requests = new RequestLogHttpFetch(new FakeHttpFetch("kino-max-swiebodzin"))
    val movies = new MsiClient(requests, "https://repertuar.maxkino.eu", KinoMaxKino, today = LocalDate.of(2026, 6, 21)).fetch()
    movies should not be empty
    requests.gets.filter(_.endsWith("/Repertoire/GetShortEventsWithFilters")) shouldBe empty
  }
}

class MsiClientSharedPortalSpec extends AnyFlatSpec with Matchers {

  // bilety.charlie.pl sells Kino Charlie's programme AND Kino Spójnia's (Aleksandrów
  // Łódzki) on the same month pages; only the labels feed's "Lokalizacja" filter
  // says which is which ("Kino Spójna" on Spójnia's events, nothing on Charlie's).
  // Recorded 2026-11-03 by `clients.tools.WriteKinoCharlie` (the feed trimmed to
  // its `filtersForEvent`, the only part the client reads).
  private val captured = LocalDate.of(2026, 11, 3)
  private def charlie(http: tools.HttpFetch, otherVenues: Set[String]) =
    new MsiClient(http, "https://bilety.charlie.pl", KinoCharlie, today = captured,
      otherVenueLocations = otherVenues).fetch()
  private lazy val recorded = new FakeHttpFetch("kino-charlie-msi")
  private lazy val split    = charlie(recorded, Set("Kino Spójna"))
  private lazy val unsplit  = charlie(recorded, Set.empty)
  private def titles(movies: Seq[CinemaMovie]) = movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).toSet

  "MsiClient (shared portal)" should "drop the other venue's films from Charlie's feed" in {
    val spojniaOnly = Set("chmurka i burza", "poznaj swojego teścia", "warsztat świętego mikołaja")
    titles(unsplit).intersect(spojniaOnly) shouldBe spojniaOnly
    titles(split).intersect(spojniaOnly) shouldBe empty
  }

  it should "keep Charlie's own screenings of a film both venues show, and only those" in {
    def times(movies: Seq[CinemaMovie]) =
      movies.filter(_.movie.title.toLowerCase(java.util.Locale.ROOT).startsWith("jak żyć")).flatMap(_.showtimes).map(_.dateTime).toSet
    val charlieOwn = LocalDateTime.of(2026, 11, 6, 17, 50)
    val spojnias   = LocalDateTime.of(2026, 11, 6, 19, 45)
    times(unsplit) should contain allOf (charlieOwn, spojnias)
    times(split) should contain(charlieOwn)
    times(split) should not contain spojnias
  }

  // The reason Charlie moved here off its homepage, which renders today only.
  it should "list Charlie's programme beyond today" in {
    split.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.size should be >= 10
  }

  it should "fail rather than list the other venue's films when the labels feed is unreadable" in {
    val noLabels = new ScriptedByUrlHttpFetch(url =>
        if (url.endsWith("/Repertoire/GetShortEventsWithFilters")) "<html><body>Repertuar</body></html>" else recorded.get(url))
    an[IllegalStateException] should be thrownBy charlie(noLabels, Set("Kino Spójna"))
  }
}
