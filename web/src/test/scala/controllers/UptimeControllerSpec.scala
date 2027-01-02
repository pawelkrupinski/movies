package controllers

import tools.SpecTimeouts

import models.{Cinema, EnrichmentUptimeService}
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.Materializer
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.{FakeRequest, Helpers}
import play.api.test.Helpers.*
import services.UptimeMonitor
import services.fallback.{FallbackEvent, FallbackState, InMemoryFallbackStore}

import java.time.Instant
import scala.concurrent.Await

/**
 * The /uptime page groups a cinema's deferred-detail enrichment health
 * ("<cinema>|enrichment") under the cinema as a sub-row, rather than letting it
 * fall into the "Other" section. `groupRows` is the pure grouping decision.
 */
class UptimeControllerSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val sys: ActorSystem = ActorSystem("uptime-controller-spec")
  private val mat: Materializer = Materializer(sys)
  private given Materializer = mat
  override def afterAll(): Unit = Await.result(sys.terminate(), SpecTimeouts.Io)

  private val fallbackStore = new InMemoryFallbackStore
  private val closures      = new services.closure.InMemoryClosureLedger
  private def controllerFor(country: models.Country) = {
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    new UptimeController(Helpers.stubControllerComponents(), TestAdminAction(), monitor,
      new UptimeBars(monitor, country.zone, _root_.tools.SpecClock.Pinned), new UptimeTriage(country),
      new UptimePage(fallbackStore, closures, country, urls = testsupport.RootUrls.siteUrls))
  }
  private val controller = controllerFor(models.Country.Poland)
  private val triage     = new UptimeTriage(models.Country.Poland)
  private val adminSession = FakeRequest().withSession("userId" -> TestAdminAction.AdminUserId)
  private def fakeRow(n: String) = ServiceRow(n, Seq.empty)

  /** A bar series, oldest→newest, from status keywords ("red"/"zero"/"green"/"empty"). */
  private def bars(statuses: String*): Seq[BarData] =
    statuses.zipWithIndex.map { case (s, i) => BarData(s"svc", i.toLong, "", "", "", s, 0, 0, 0, Seq.empty, fallback = false, thin = false) }
  /** A `statusesOf` lookup giving named services a crafted verdict, else no activity. */
  private def statusesFrom(crafted: Map[String, Seq[String]]): String => Seq[String] =
    n => crafted.getOrElse(n, Seq.empty)
  private val noStatuses: String => Seq[String] = _ => Seq.empty
  /** No error text recorded — every red row is a plain failure, never "gone". */
  private val noErrors: String => Seq[String] = _ => Seq.empty
  private def errorsFrom(crafted: Map[String, Seq[String]]): String => Seq[String] =
    n => crafted.getOrElse(n, Seq.empty)

  private def fallbackState(name: String, active: Boolean) = FallbackState(
    cinema = name, active = active, fallbackSource = "Filmweb", fallbackRef = Some("2180"),
    since = Some(Instant.ofEpochMilli(1_700_000_000_000L)), lastReason = Some("RuntimeException: down"),
    consecutiveFailures = if active then 2 else 0,
    lastPrimaryProbeAt = Some(Instant.ofEpochMilli(1_700_000_100_000L)),
    nextPrimaryProbeAt = if active then Some(Instant.ofEpochMilli(1_700_001_000_000L)) else None,
    updatedAt = Instant.ofEpochMilli(1_700_000_200_000L),
    history = List(FallbackEvent(Instant.ofEpochMilli(1_700_000_000_000L), FallbackEvent.Enter, "down"))
  )

  // A real cinema that the controller will place under "Cinemas" via Cinema.byCity.
  private val cinema = Cinema.byCity.head._2.head.displayName

  // A German venue, and the region it belongs to. This used to be the shared name "Studio"
  // — one cinema in Opole, another in Germany's roster — which the page, grouping by the
  // all-country `Cinema.byCity` with no country filter, rendered under an "Opole" header on
  // the German deployment, and rendered twice. `GermanRoster` no longer lets a generated
  // venue reuse a name a hand-declared cinema already holds (see `SourceWireKeySpec`: the
  // name is the wire key slots are STORED under, so the collision was corrupting far more
  // than this page), so no shared name exists to test with any more. The country scoping
  // this test was added for still matters and is what it now asserts directly.
  private val germanCinema = models.Country.Germany.cities.head.cinemas.head.displayName
  private def regionOf(country: models.Country, cinema: String) =
    country.cities.find(_.cinemas.exists(_.displayName == cinema)).get.labels.nominative

  "groupRows on a German deployment" should "group a German venue under its own region, once" in {
    val sections = new UptimeTriage(models.Country.Germany).groupRows(Set(germanCinema), noStatuses, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity

    cinemasByCity.map(_._1) should contain (regionOf(models.Country.Germany, germanCinema))
    // One cinema, one row — not one per country whose roster happens to share the name.
    cinemasByCity.flatMap(_._2).count(_.name == germanCinema) shouldBe 1
  }

  it should "never render another country's cities at all" in {
    val active = models.Country.Germany.cities.flatMap(_.cinemas).map(_.displayName).toSet
    val sections = new UptimeTriage(models.Country.Germany).groupRows(active, noStatuses, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity

    val germanRegions = models.Country.Germany.cities.map(_.labels.nominative).toSet
    cinemasByCity.map(_._1).filterNot(germanRegions.contains) shouldBe empty
  }

  "groupRows on the Polish deployment" should "not render German regions" in {
    val active = models.Country.Poland.cities.flatMap(_.cinemas).map(_.displayName).toSet
    val sections = triage.groupRows(active, noStatuses, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity

    val polishCities = models.Country.Poland.cities.map(_.labels.nominative).toSet
    cinemasByCity.map(_._1).filterNot(polishCities.contains) shouldBe empty
  }

  "groupRows" should "attach a cinema's |enrichment service as a sub-row, never in Other" in {
    val enrich = EnrichmentUptimeService.forCinema(cinema)
    val active = Set(cinema, enrich, "Some Other Service")

    val sections = triage.groupRows(active, noStatuses, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity
    val other = sections.other

    val row = cinemasByCity.flatMap(_._2).find(_.name == cinema).get
    row.enrichment.map(_.name) shouldBe Some(enrich)         // grouped under its cinema
    other.map(_.name) should contain("Some Other Service")   // genuine "other" still shows
    other.map(_.name) should not contain enrich              // enrichment is NOT a standalone Other row
  }

  it should "leave a cinema without an active enrichment service un-subrowed" in {
    val sections = triage.groupRows(Set(cinema), noStatuses, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity
    cinemasByCity.flatMap(_._2).find(_.name == cinema).get.enrichment shouldBe None
  }

  // Cinema City fetches each film's detail once per network and records its
  // health as a single "Cinema City Enrichment" entry — a standalone enrichment
  // service, not a per-venue sub-row and not adrift in "Other".
  it should "list the network-level Cinema City Enrichment as a standalone enrichment service" in {
    val sections = triage.groupRows(Set("Cinema City Enrichment", "Some Other Service"), noStatuses, noErrors, fakeRow)
    val services = sections.services
    val other = sections.other
    services.map(_.name) should contain("Cinema City Enrichment")
    other.map(_.name)    should not contain "Cinema City Enrichment"
  }

  // The chain-wide enrichment row leads the Global section, ahead of the
  // external rating sources.
  it should "render Cinema City Enrichment first among enrichment services" in {
    val sections = triage.groupRows(Set("Cinema City Enrichment", "TMDB", "IMDb"), noStatuses, noErrors, fakeRow)
    val services = sections.services
    services.map(_.name).head shouldBe "Cinema City Enrichment"
  }

  // Cineworld's details come with its listing, so it has no chain-wide enrichment service: a leftover
  // "Cineworld Enrichment" name is no enrichment service any more.
  it should "list no Cineworld Enrichment among the enrichment services" in {
    val sections = triage.groupRows(Set("Cineworld Enrichment", "TMDB"), noStatuses, noErrors, fakeRow)
    sections.services.map(_.name) should not contain "Cineworld Enrichment"
  }

  // ── Triage: failing / no-screenings lead, pulled out of the city group ───────
  private val city = Cinema.byCity.head._1

  "triage grouping" should "promote a cinema failing its last 3 scrapes into Failing, tagged with its city" in {
    val statuses = statusesFrom(Map(cinema -> Seq("green", "red", "red", "red")))
    val sections = triage.groupRows(Set(cinema), statuses, noErrors, fakeRow)
    val failing = sections.failing
    val zero = sections.zero
    val cinemasByCity = sections.cinemasByCity

    failing.map(_.row.name) should contain(cinema)
    failing.find(_.row.name == cinema).get.city shouldBe Some(city)
    zero.map(_.row.name) should not contain cinema
    cinemasByCity.flatMap(_._2).map(_.name) should not contain cinema   // removed from its city group
  }

  it should "promote a cinema returning no screenings into the No-screenings section" in {
    val statuses = statusesFrom(Map(cinema -> Seq("zero", "zero", "zero")))
    val sections = triage.groupRows(Set(cinema), statuses, noErrors, fakeRow)
    val failing = sections.failing
    val zero = sections.zero
    val cinemasByCity = sections.cinemasByCity
    zero.map(_.row.name) should contain(cinema)
    failing.map(_.row.name) should not contain cinema
    cinemasByCity.flatMap(_._2).map(_.name) should not contain cinema
  }

  // Green on its last 3 scrapes, but each one held no screening in the next 72h —
  // the Polonez shape. Its own triage section, so it shows even where a large
  // roster hides healthy rows.
  it should "promote a cinema whose last 3 scrapes were all thin into the thin section" in {
    val statuses = statusesFrom(Map(cinema -> Seq("thin", "thin", "thin")))
    val sections = triage.groupRows(Set(cinema), statuses, noErrors, fakeRow)
    sections.thin.map(_.row.name) should contain(cinema)
    sections.zero shouldBe empty
    sections.cinemasByCity.flatMap(_._2).map(_.name) should not contain cinema
  }

  it should "keep a cinema healthy when only some of its last 3 scrapes were thin" in {
    val statuses = statusesFrom(Map(cinema -> Seq("green", "thin", "thin")))
    val sections = triage.groupRows(Set(cinema), statuses, noErrors, fakeRow)
    sections.thin shouldBe empty
    sections.cinemasByCity.flatMap(_._2).map(_.name) should contain(cinema)
  }

  it should "keep a healthy cinema in its city group, out of triage" in {
    val statuses = statusesFrom(Map(cinema -> Seq("green", "green", "green")))
    val sections = triage.groupRows(Set(cinema), statuses, noErrors, fakeRow)
    val failing = sections.failing
    val zero = sections.zero
    val cinemasByCity = sections.cinemasByCity
    failing shouldBe empty
    zero shouldBe empty
    cinemasByCity.flatMap(_._2).map(_.name) should contain(cinema)
  }

  it should "treat a lone red blip among greens as healthy (needs all of the last 3 red)" in {
    val statuses = statusesFrom(Map(cinema -> Seq("green", "green", "red")))
    val sections = triage.groupRows(Set(cinema), statuses, noErrors, fakeRow)
    val failing = sections.failing
    val cinemasByCity = sections.cinemasByCity
    failing.map(_.row.name) should not contain cinema
    cinemasByCity.flatMap(_._2).map(_.name) should contain(cinema)
  }

  it should "promote a failing enrichment service (no city) into Failing, not the enrichment section" in {
    val statuses = statusesFrom(Map("TMDB" -> Seq("red", "red", "red")))
    val sections = triage.groupRows(Set("TMDB"), statuses, noErrors, fakeRow)
    val failing = sections.failing
    val services = sections.services
    failing.map(_.row.name) should contain("TMDB")
    failing.find(_.row.name == "TMDB").get.city shouldBe None
    services.map(_.name) should not contain "TMDB"
  }

  it should "promote a cinema whose enrichment sub-row is failing, keeping the pair together" in {
    val enrich = EnrichmentUptimeService.forCinema(cinema)
    val statuses = statusesFrom(Map(cinema -> Seq("green", "green", "green"), enrich -> Seq("red", "red", "red")))
    val sections = triage.groupRows(Set(cinema, enrich), statuses, noErrors, fakeRow)
    val failing = sections.failing
    val cinemasByCity = sections.cinemasByCity

    failing.map(_.row.name) should contain(cinema)
    failing.find(_.row.name == cinema).get.row.enrichment.map(_.name) shouldBe Some(enrich)
    cinemasByCity.flatMap(_._2).map(_.name) should not contain cinema
  }

  // ── Cost: a row nobody renders must not be materialised ─────────────────────
  // The US registers one uptime service per venue (5,031), and `groupRows` used to
  // build every row's full 96-slot bar series just to CLASSIFY it — 484k BarData,
  // which OOM-killed the US web pod (`OutOfMemoryError: Java heap space`, 2026-08-31)
  // and took the public site down with it, because `pekko.jvm-exit-on-fatal-error`
  // exits the JVM. Classification reads statuses; only rendered rows need bars.

  "groupRows on a large roster" should "materialise a bar series only for the rows it renders" in {
    val us = models.Country.UnitedStates
    val venues = us.cities.flatMap(_.cinemas).map(_.displayName)
    venues.size should be > 1000
    var materialised = 0
    val countingRow = (n: String) => { materialised += 1; ServiceRow(n, Seq.empty) }

    val sections = new UptimeTriage(us).groupRows(venues.toSet, _ => Seq.empty, noErrors, countingRow)
    val failing = sections.failing
    val zero = sections.zero
    val cinemasByCity = sections.cinemasByCity
    val services = sections.services
    val other = sections.other

    val rendered = failing.size + zero.size + cinemasByCity.map(_._2.size).sum + services.size + other.size
    materialised shouldBe rendered
    materialised should be < venues.size
  }

  it should "collapse the healthy-cinema section rather than render thousands of rows" in {
    val us = models.Country.UnitedStates
    val venues = us.cities.flatMap(_.cinemas).map(_.displayName)
    val sections = new UptimeTriage(us).groupRows(venues.toSet, _ => Seq.empty, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity
    cinemasByCity shouldBe empty
  }

  // The thin section scales with the roster like the healthy one: a feed change
  // that left most of a large country thin would otherwise build a 96-slot row
  // for every venue — the load that OOM-killed the US web pod on 2026-08-31.
  it should "collapse the thin section past the same render cap, building no rows for it" in {
    val us = models.Country.UnitedStates
    val venues = us.cities.flatMap(_.cinemas).map(_.displayName)
    var built = 0
    val counting: String => ServiceRow = n => { built += 1; fakeRow(n) }
    val sections = new UptimeTriage(us).groupRows(venues.toSet, _ => Seq("thin", "thin", "thin"), noErrors, counting)
    sections.thin shouldBe empty
    sections.hiddenThin shouldBe venues.distinct.size
    built should be < 100
  }

  it should "still surface a failing venue from a large roster" in {
    val us = models.Country.UnitedStates
    val venues = us.cities.flatMap(_.cinemas).map(_.displayName)
    val broken = venues.head
    val sections = new UptimeTriage(us).groupRows(
      venues.toSet, n => if n == broken then Seq("red", "red", "red") else Seq.empty, noErrors, fakeRow)
    val failing = sections.failing
    failing.map(_.row.name) should contain(broken)
  }

  it should "keep a small roster's healthy cinemas grouped by city" in {
    val sections = triage.groupRows(Set(cinema), _ => Seq.empty, noErrors, fakeRow)
    val cinemasByCity = sections.cinemasByCity
    cinemasByCity.flatMap(_._2).map(_.name) should contain(cinema)
  }

  "the rendered /uptime page" should "say how many thin venues it left out" in {
    val html = views.UptimePage.html(hiddenThin = 812, current = models.Country.UnitedStates)
    html should include ("812 venues with nothing in the next 72h not listed")
  }

  it should "show a bespoke client's marker as just \"Custom\", with the city on hover" in {
    val failing = Seq(FlaggedRow(
      ServiceRow("Kino Rialto", bars("red", "red", "red"), tags = Set("custom:RialtoClient")),
      Some("Poznań")))
    val html = views.UptimePage.html(failing = failing)
    html should include ("Failing — last 3 scrapes")
    html should include ("""data-city="Poznań"""")           // city pops on name hover (instant tooltip)
    html should include ("tag-custom")                       // styled by kind
    html should include (">Custom<")                         // bespoke clients read just "Custom"
    html should include ("""title="RialtoClient"""")         // the actual class on hover
    html should not include "city-chip"                      // city is no longer a visible chip
  }

  it should "name the client for a shared marker, stripping the Client/Scraper suffix" in {
    val failing = Seq(FlaggedRow(
      ServiceRow("Kino Tatry", bars("red", "red", "red"), tags = Set("shared:FilmwebShowtimesClient")),
      None))
    val html = views.UptimePage.html(failing = failing)
    html should include ("tag-shared")
    html should include (">FilmwebShowtimes<")                 // suffix dropped for the chip
    html should include ("""title="FilmwebShowtimesClient"""") // full class on hover
  }

  // A venue every source dropped but that is still open (ACME, Lambertville) must be in front of
  // an operator as a coverage gap, apart from one that has closed and awaits its retirement.
  "the /uptime page's dropped-venue section" should "list coverage gaps apart from closures, each with its evidence" in {
    import services.closure.{LedgerEntry, LedgerKind}
    val at = java.time.Instant.parse("2026-10-01T09:00:00Z")
    closures.record("ACME Screening Room Lambertville", LedgerEntry(LedgerKind.SourceDropped, at,
      "Aggregator page gone since 2026-08-31 (HTTP 404). Venue itself: OPEN: own site https://www.acmescreeningroom.org/ answered with no closure notice."))
    closures.record("Kino Gone", LedgerEntry(LedgerKind.Closed, at, "Venue itself: CLOSED: own site https://kino-gone.example/ answered HTTP 410."))
    try {
      val html = contentAsString(controller.index(adminSession))
      html should include ("Dropped by every source — coverage gaps and closures (2)")
      html should include ("open — needs a new source")
      html should include ("closed — retirement pending")
      html should include ("OPEN: own site https://www.acmescreeningroom.org/ answered with no closure notice")
      html.indexOf("ACME Screening Room Lambertville") should be < html.indexOf("Kino Gone")   // gaps first
    } finally { closures.withdraw("ACME Screening Room Lambertville"); closures.withdraw("Kino Gone") }
  }

  "the /uptime page's aggregator-fallback section" should "list only the cinemas currently on fallback — not recovered or by-design venues" in {
    fallbackStore.put(fallbackState("Kino Praha", active = true))
    fallbackStore.put(fallbackState("Kino Iluzjon", active = false))   // recovered (inactive, has history)

    val result = controller.index(adminSession)
    status(result) shouldBe OK
    val html = contentAsString(result)
    html should include ("Aggregator fallback — currently on fallback (1)")
    html should include ("Kino Praha")              // active fallback shown
    html should include ("RuntimeException: down")  // the active row's reason rendered
    // The recovered table and Filmweb-only-by-design table were dropped …
    html should not include ("Recently recovered")
    html should not include ("Kino Iluzjon")        // recovered cinema no longer surfaced
    html should not include ("Filmweb-only by design")
  }

  // ── Auth gate: /uptime is an operational page, closed like the title-rules
  //    editor (login session + ADMIN_ALLOWLIST). ───────────────────────────────
  "the /uptime gate" should "401 an anonymous request" in {
    status(controller.index(FakeRequest())) shouldBe UNAUTHORIZED
  }

  it should "403 a logged-in user whose email is not on the allowlist" in {
    val monitor  = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val outsider = new UptimeController(Helpers.stubControllerComponents(),
      TestAdminAction(allow = Set("someone-else@example.com")), monitor,
      new UptimeBars(monitor, models.Country.Poland.zone, _root_.tools.SpecClock.Pinned), new UptimeTriage(models.Country.Poland),
      new UptimePage(fallbackStore, closures, models.Country.Poland, urls = testsupport.RootUrls.siteUrls))
    status(outsider.index(adminSession)) shouldBe FORBIDDEN
  }

  it should "render /uptime for an allowlisted admin" in {
    status(controller.index(adminSession)) shouldBe OK
  }

  it should "read the clock once per render, for the bars' slots and the 1h averages alike" in {
    val clock   = _root_.tools.MutableClock(java.time.Instant.parse("2026-06-01T10:00:00Z")).movingEachReadBy(java.time.Duration.ofMinutes(20))
    val monitor = new UptimeMonitor(clock = clock, sleep = _ => ())
    monitor.recordSuccess("TMDB", 100L)
    val page = new UptimeController(Helpers.stubControllerComponents(), TestAdminAction(), monitor,
      new UptimeBars(monitor, models.Country.Poland.zone, clock), new UptimeTriage(models.Country.Poland),
      new UptimePage(fallbackStore, closures, models.Country.Poland, urls = testsupport.RootUrls.siteUrls))
    val before = clock.readCount

    status(page.index(adminSession)) shouldBe OK

    clock.readCount - before shouldBe 1
  }

  // ── Gone upstream ───────────────────────────────────────────────────────────
  // Both aggregators keep advertising venues whose pages are dead: 2 of the US
  // roster's flicks.us pages and 21 of Germany's filmstarts.de ones 404 forever,
  // and re-harvesting cannot drop them because they are still in the sitemaps the
  // roster is built from. Those rows WERE the whole Failing section on both
  // deployments, which is how a section meant for "something broke today" became
  // unreadable.
  private val NotFound = "HttpStatusException: HTTP 404 for GET https://www.flicks.us/cinema/acme-theatre-riverton/"

  "a venue whose page 404s" should "be listed as gone, not as failing" in {
    val sections = triage.groupRows(Set(cinema),
      statusesFrom(Map(cinema -> Seq("red", "red", "red"))),
      errorsFrom(Map(cinema -> Seq(NotFound, NotFound, NotFound))), fakeRow)

    sections.gone.map(_.row.name) shouldBe Seq(cinema)
    sections.failing              shouldBe empty
  }

  // The distinction is the error text and nothing else: a page that EXISTS and is
  // refusing or timing out is a real failure someone can act on. A single non-404
  // is only tolerated once durable evidence clearly dominates it (see below) — with
  // one 404 and one 503, durable evidence does not, so this stays failing.
  it should "stay failing when a non-404 is not clearly outnumbered" in {
    val sections = triage.groupRows(Set(cinema),
      statusesFrom(Map(cinema -> Seq("red", "red", "red"))),
      errorsFrom(Map(cinema -> Seq(NotFound, "HttpStatusException: HTTP 503 for GET https://x/"))), fakeRow)

    sections.failing.map(_.row.name) shouldBe Seq(cinema)
    sections.gone                    shouldBe empty
  }

  // filmstarts.de/kinoprogramm/kino/A0100/ (Kino Center) 404s on 8 of its last 9
  // recorded attempts, with one HTTP 503 mixed in — a WAF hiccup or a rate limit,
  // not evidence the page might come back (confirmed still 404 live). Requiring
  // EVERY recent error to be durable kept it stuck in Failing forever, since a
  // fresh stray non-404 could always land inside the 3-bucket window before the
  // last one aged out. One outlier, clearly outnumbered by durable evidence,
  // should not block quarantine.
  it should "tolerate a single stray non-404 clearly outnumbered by 404s" in {
    val sections = triage.groupRows(Set(cinema),
      statusesFrom(Map(cinema -> Seq("red", "red", "red"))),
      errorsFrom(Map(cinema -> Seq(
        NotFound, NotFound, "HttpStatusException: HTTP 503 for GET https://x/",
        NotFound, NotFound, NotFound, NotFound, NotFound, NotFound))), fakeRow)

    sections.gone.map(_.row.name) shouldBe Seq(cinema)
    sections.failing               shouldBe empty
  }

  // Two non-404s among five is not "a single stray outlier" — that is a venue
  // flickering between gone and merely broken, which stays in Failing.
  it should "stay failing when non-404s are more than a single outlier" in {
    val sections = triage.groupRows(Set(cinema),
      statusesFrom(Map(cinema -> Seq("red", "red", "red"))),
      errorsFrom(Map(cinema -> Seq(
        NotFound, NotFound, NotFound,
        "HttpStatusException: HTTP 503 for GET https://x/",
        "HttpStatusException: HTTP 500 for GET https://x/"))), fakeRow)

    sections.failing.map(_.row.name) shouldBe Seq(cinema)
    sections.gone                    shouldBe empty
  }

  // A red row with no error text recorded says nothing about WHY, and a guess
  // that empties the Failing section is the expensive way to be wrong.
  it should "stay failing when nothing says why it failed" in {
    val sections = triage.groupRows(Set(cinema),
      statusesFrom(Map(cinema -> Seq("red", "red", "red"))), noErrors, fakeRow)

    sections.failing.map(_.row.name) shouldBe Seq(cinema)
    sections.gone                    shouldBe empty
  }

  // The cinema is one unit: its scrape row and its |enrichment sub-row travel
  // together, and a live enrichment failure is worth acting on even though the
  // venue's own page is gone.
  it should "go back to failing when its enrichment is failing too" in {
    val enrichment = EnrichmentUptimeService.forCinema(cinema)
    val sections = triage.groupRows(Set(cinema, enrichment),
      statusesFrom(Map(cinema -> Seq("red", "red", "red"), enrichment -> Seq("red", "red", "red"))),
      errorsFrom(Map(cinema -> Seq(NotFound, NotFound))), fakeRow)

    sections.failing.map(_.row.name) shouldBe Seq(cinema)
    sections.gone                    shouldBe empty
  }

  it should "come back the moment the page returns" in {
    val sections = triage.groupRows(Set(cinema),
      statusesFrom(Map(cinema -> Seq("red", "red", "green"))),
      errorsFrom(Map(cinema -> Seq(NotFound, NotFound))), fakeRow)

    sections.gone    shouldBe empty
    sections.failing shouldBe empty
  }

  // A default-locale "MMM" rendered "wrz" on a pl_PL JVM and "Sept" on en_GB.
  "the uptime page's timestamps" should "name months in English whatever the JVM's default locale" in {
    val formats = UptimeBars.Formats(models.Country.Poland.zone)
    Seq(formats.timeFmt, formats.dateFmt, formats.tsFmt)
      .foreach(_.getLocale shouldBe java.util.Locale.ENGLISH)
    formats.tsFmt.format(java.time.Instant.parse("2026-09-28T10:15:00Z")) shouldBe "28 Sep 12:15"
  }

  it should "be in the deployment's own country's time, not Warsaw's" in {
    // The UK page stamped every bar an hour ahead of the operator reading it in London.
    UptimeBars.Formats(models.Country.UnitedKingdom.zone).tsFmt
      .format(java.time.Instant.parse("2026-09-28T10:15:00Z")) shouldBe "28 Sep 11:15"
  }
}
