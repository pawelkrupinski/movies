package services.cinemas.roster

import models.CitySlug
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.roster.RosterAuditFixtures.*
import services.cinemas.roster.RosterFinding.*
import services.cinemas.roster.SourceReading.*
import tools.{FetchedPage, HttpStatusException}

/** The online audit's decisions, replayed on the source pages behind the three
 *  roster mistakes found 2026-09-23 — each as it was wired, then as fixed. */
class RosterLocationAuditSpec extends AnyFlatSpec with Matchers {

  private val NoBody = ""

  /** A recorded web: URL → (where its redirects end, which fixture it serves). */
  private def web(pages: (String, (String, String))*): String => FetchedPage = {
    val byUrl = pages.toMap
    url => byUrl.get(url).map { case (finalUrl, fixture) => FetchedPage(finalUrl, if fixture == NoBody then "" else page(fixture)) }
      .getOrElse(throw new HttpStatusException(404, "GET", url, None))
  }

  private def audit(fetch: String => FetchedPage, venues: AuditedVenue*): Seq[RosterFinding] =
    RosterLocationAudit.findings(venues.map(v => v -> RosterSourceReader.read(fetch)(v)))

  private val SrodaUrl = "https://www.bilety24.pl/kino/organizator/kino-baszta-477"

  "the online roster audit" should "catch Braniewo's Baszta read off Środa Wielkopolska's organiser" in {
    val asWired = "https://www.bilety24.pl/kino/organizator/kino-baszta-w-braniewie-477"
    val found = audit(web(asWired -> (SrodaUrl, Sroda477)), AuditedVenue(CitySlug("elblag"), "Baszta", asWired, Seq("Braniewo")))
    found.collect { case TownMismatch(_, p) => p.town } shouldBe Seq("Środa Wielkopolska")
    found.collect { case StaleUrl(_, finalUrl) => finalUrl } shouldBe Seq(SrodaUrl)
  }

  it should "pass Braniewo's Baszta read off its own Filmweb page" in {
    val fixed = "https://www.filmweb.pl/cinema/-2352"
    audit(web(filmwebInfo(2352) -> (filmwebInfo(2352), Braniewo2352)),
      AuditedVenue(CitySlug("elblag"), "Baszta", fixed, Seq("Braniewo"))) shouldBe empty
  }

  it should "catch Koło's Kino nad Wartą read off Konin's culture centre, and pass it on its own Filmweb id" in {
    val asWired = "https://www.bilety24.pl/kino/organizator/koninskie-centrum-kultury-1626"
    audit(web(asWired -> (asWired, Konin1626)), AuditedVenue(CitySlug("konin"), "Kino nad Wartą", asWired, Seq("Koło")))
      .collect { case TownMismatch(_, p) => p.town } shouldBe Seq("Konin")

    val fixed = "https://www.filmweb.pl/cinema/-1526"
    audit(web(filmwebInfo(1526) -> (filmwebInfo(1526), Kolo1526)),
      AuditedVenue(CitySlug("konin"), "Kino nad Wartą", fixed, Seq("Koło"))) shouldBe empty
  }

  it should "catch Kino Etiuda wired twice, by the one address both sources publish" in {
    val bilety24 = "https://www.bilety24.pl/kino/organizator/miejskie-centrum-kultury-w-ostrowcu-swietokrzyskim-1389"
    val filmweb  = "https://www.filmweb.pl/cinema/-3024"
    val ostrowiec = Seq("Ostrowiec Świętokrzyski")
    val found = audit(
      web(bilety24 -> (bilety24, Ostrowiec1389),
          filmwebInfo(3024) -> (filmwebInfo(3024), EtiudaObk3024)),
      AuditedVenue(CitySlug("ostrowiec-swietokrzyski"), "Kino Etiuda", bilety24, ostrowiec),
      AuditedVenue(CitySlug("ostrowiec-swietokrzyski"), "Kino Etiuda OBK", filmweb, ostrowiec))
    found.collect { case SharedAddress(venues, _, street) => (venues.map(_.cinema).sorted, street) } shouldBe
      Seq((Seq("Kino Etiuda", "Kino Etiuda OBK"), "Siennieńska 54"))
    found.filter(_.failing) should have size 1
  }

  // Filmweb 1658 and 1850 were once let through as two screens of one culture
  // centre; they are one screen whose programme Filmweb splits across two ids,
  // sharing slots (biletyna sells all of it in the one hall, 2026-09-27).
  it should "flag the two Filmweb listings of Międzyrzec's one screen at Warszawska 37" in {
    val miedzyrzec = Seq("Międzyrzec Podlaski")
    val found = audit(web(filmwebInfo(1658) -> (filmwebInfo(1658), Slawa1658), filmwebInfo(1850) -> (filmwebInfo(1850), ZaRogiem1850)),
      AuditedVenue(CitySlug("siedlce"), "Kino Sława", "https://www.filmweb.pl/cinema/-1658", miedzyrzec),
      AuditedVenue(CitySlug("siedlce"), "Kino za Rogiem Międzyrzec", "https://www.filmweb.pl/cinema/-1850", miedzyrzec))
    found.collect { case SharedAddress(venues, _, _) => venues.map(_.cinema).sorted } shouldBe
      Seq(Seq("Kino Sława", "Kino za Rogiem Międzyrzec"))
  }

  it should "pass a source spelling the town's qualifier with another ending" in {
    audit(web(filmwebInfo(2348) -> (filmwebInfo(2348), Wars2348)),
      AuditedVenue(CitySlug("lomza"), "Kino Wars", "https://www.filmweb.pl/cinema/-2348", Seq("Wysokie Mazowieckie"))) shouldBe empty
  }

  it should "report a venue its source dropped — a 404, or a redirect off every venue page" in {
    val dropped  = "https://www.bilety24.pl/kino/organizator/kino-zamkniete-999999"
    val unknown  = "https://www.filmweb.pl/cinema/-999999"
    val found = audit(
      web(dropped -> ("https://www.bilety24.pl/", Konin1626),       // bilety24 302s an unknown id home
          filmwebInfo(999999) -> (filmwebInfo(999999), NoBody)),   // Filmweb answers 204
      AuditedVenue(CitySlug("konin"), "Gone", dropped, Seq("Konin")), AuditedVenue(CitySlug("konin"), "Unknown", unknown, Seq("Konin")))
    found.collect { case SourceGone(v, _) => v.cinema } shouldBe Seq("Gone", "Unknown")
  }

  it should "list a page it could not fetch this time without failing on it, and hand throttling back to the pool" in {
    val url = "https://www.filmweb.pl/cinema/-1526"
    val venue = AuditedVenue(CitySlug("konin"), "Kino nad Wartą", url, Seq("Koło"))
    val flaky: String => FetchedPage = u => throw new HttpStatusException(500, "GET", u, None)
    val found = audit(flaky, venue)
    found.map(_.failing) shouldBe Seq(false)

    val throttled: String => FetchedPage = u => throw new HttpStatusException(429, "GET", u, None)
    an [HttpStatusException] should be thrownBy RosterSourceReader.read(throttled)(venue)
  }

  // The first live run read no Filmweb page at all (an http:// redirect hop the
  // client refused) and still came out clean. A run that checked almost nothing
  // fails instead.
  it should "fail a run that read no town off most of its pages" in {
    val venues = (1 to 5).map(i => AuditedVenue(CitySlug("konin"), s"V$i", s"https://www.filmweb.pl/cinema/-$i", Seq("Konin")))
    val readings = venues.take(3).map(_ -> Unlocated("https://www.filmweb.pl/showtimes/Konin/V-1")) ++
                   venues.drop(3).map(_ -> Unreachable("HTTP 301"))
    RosterLocationAudit.findings(readings).collect { case c: LowCoverage => c.unchecked } shouldBe Seq(5)
  }

  it should "catch a venue whose source places it in another region, however its town is spelled" in {
    val url = "https://www.filmweb.pl/cinema/-1526"
    val koloWebs = web(filmwebInfo(1526) -> (filmwebInfo(1526), Kolo1526))
    // Koło as a /krakow/ venue — the town agrees with the annotation, the map does not.
    audit(koloWebs, AuditedVenue(CitySlug("krakow"), "Kino nad Wartą", url, Seq("Koło"), hubOf("krakow")))
      .collect { case FarFromHub(v, _, km) => (v.cinema, km.round) } shouldBe Seq("Kino nad Wartą" -> 254L)
    // …and as the /konin/ venue it is, 27 km out.
    audit(koloWebs, AuditedVenue(CitySlug("konin"), "Kino nad Wartą", url, Seq("Koło"), hubOf("konin"))) shouldBe empty
  }

  it should "count a venue at the limit from its city page as near, and one past it as far" in {
    RosterLocationAudit.isFar(RosterLocationAudit.MaxKmFromHub) shouldBe false
    RosterLocationAudit.isFar(RosterLocationAudit.MaxKmFromHub + 0.001) shouldBe true
  }

  it should "not call an address stale for the trailing slash its redirects add" in {
    audit(web(filmwebInfo(1526) -> (filmwebInfo(1526) + "/", Kolo1526)), Wired) shouldBe empty
  }

  it should "blame itself only past the pages it allows to name no town" in {
    def unread(pages: Int) = RosterLocationAudit.findings(Seq.fill(pages)(Wired -> Unlocated(WiredUrl)))
    unread(2).collect { case c: LowCoverage => c } shouldBe empty
    unread(3).collect { case c: LowCoverage => c } shouldBe Seq(LowCoverage(3, 0))
  }

  private val WiredUrl = "https://www.filmweb.pl/cinema/-1526"
  private val Wired    = AuditedVenue(CitySlug("konin"), "Kino nad Wartą", WiredUrl, Seq("Koło"))

  "the source reader" should "say why a page gave no reading" in {
    def read(sourceUrl: String)(fetch: String => FetchedPage) = RosterSourceReader.read(fetch)(Wired.copy(sourceUrl = sourceUrl))
    val organiser = "https://www.bilety24.pl/kino/organizator/kino-zamkniete-999999"
    read("https://example.com/kino")(FetchedPage(_, "")) shouldBe Unreachable("no reader for this source")
    read(organiser)(_ => FetchedPage("https://www.bilety24.pl/", "")) shouldBe Gone("answered from https://www.bilety24.pl/ with no venue")
    read(organiser)(url => throw new HttpStatusException(404, "GET", url, None)) shouldBe Gone("HTTP 404")
    read(organiser)(_ => throw new IllegalStateException("connection reset")) shouldBe Unreachable("IllegalStateException: connection reset")
  }

  private val InKonin = PublishedVenue("Konin", Some("Okólna 47a"))

  /** Every finding, whether it fails the run, and the line it reads as. */
  private val Described: Seq[(RosterFinding, Boolean, String)] = Seq(
    (TownMismatch(Wired.copy(expectedTowns = Seq("Koło", "Kolo")), InKonin), true,
      s"Kino nad Wartą (/konin/): source says **Konin** (Okólna 47a), we say Koło / Kolo — $WiredUrl"),
    (TownMismatch(Wired, InKonin.copy(street = None)), true,
      s"Kino nad Wartą (/konin/): source says **Konin**, we say Koło — $WiredUrl"),
    (SharedAddress(Seq(Wired, Wired.copy(cinema = "Oskard")), "Konin", "Okólna 47a"), true,
      s"Okólna 47a, Konin is published for 2 venues: Kino nad Wartą (/konin/) $WiredUrl; Oskard (/konin/) $WiredUrl"),
    (FarFromHub(Wired, InKonin, 254.4), true,
      s"Kino nad Wartą (/konin/): source places it in **Konin**, 254 km from /konin/ — $WiredUrl"),
    (StaleUrl(Wired, "https://moved.example"), true,
      s"Kino nad Wartą (/konin/): $WiredUrl redirects to https://moved.example — wire the address the source publishes"),
    (SourceGone(Wired, "HTTP 404"), true, s"Kino nad Wartą (/konin/): source no longer lists it (HTTP 404) — $WiredUrl"),
    (LowCoverage(5, 1), true,
      "5 venue pages read no town (vs 1 that did) — has a source changed its layout or started blocking us?"),
    (NoTownOnPage(Wired), false, s"Kino nad Wartą (/konin/): page names no town — $WiredUrl"),
    (NotChecked(Wired, "HTTP 500"), false, s"Kino nad Wartą (/konin/): not checked (HTTP 500) — $WiredUrl"),
    (DirectoryNotRead("Helios", 4, "HTTP 403", failing = false), false,
      "Helios's venue list: not read (HTTP 403) — its 4 venues not checked"))

  "a finding" should "say what is wrong, where, and whether it fails the run" in {
    Described.map { case (finding, _, _) => finding.failing -> finding.describe } shouldBe Described.map { case (_, failing, text) => failing -> text }
  }

  "the job summary" should "list the mismatches apart from what was not checked" in {
    val readings = Seq(Wired -> Located(InKonin, WiredUrl), Wired -> Unlocated(WiredUrl))
    RosterLocationAudit.markdown(readings, Seq(SourceGone(Wired, "a"), SourceGone(Wired, "b"), NoTownOnPage(Wired)), "2 pages/s") shouldBe
      s"""## Cinema roster audit
         |
         |2 venue source pages fetched, 1 named a town. 2 pages/s
         |
         |### Mismatches (2)
         |
         |- Kino nad Wartą (/konin/): source no longer lists it (a) — $WiredUrl
         |- Kino nad Wartą (/konin/): source no longer lists it (b) — $WiredUrl
         |
         |### Not checked (1)
         |
         |- Kino nad Wartą (/konin/): page names no town — $WiredUrl
         |""".stripMargin
  }

  it should "say so when nothing mismatches, with no empty section" in {
    RosterLocationAudit.markdown(Nil, Nil, "idle") shouldBe
      """## Cinema roster audit
        |
        |0 venue source pages fetched, 0 named a town. idle
        |
        |**No roster mismatches.**
        |""".stripMargin
  }

  /** The centre of the Polish page `slug` — what `RosterSourceReader` records as a venue's hub. */
  private def hubOf(slug: String) = Some(models.Country.Poland.bySlug(CitySlug(slug)).centre)

  "streetKey" should "read bilety24's and Filmweb's spellings of one street alike" in {
    RosterLocationAudit.streetKey("ul. Siennieńska 54") shouldBe RosterLocationAudit.streetKey("Siennieńska 54")
    RosterLocationAudit.streetKey("Siennieńska 54") shouldBe "siennienska-54"
  }

  "a throttled source page" should "be thrown back for the pool to slow down on, never recorded as the venue's answer" in {
    val venue = AuditedVenue(CitySlug("elblag"), "Baszta", "https://www.filmweb.pl/cinema/-2352", Seq("Braniewo"))
    Seq(429, 503).foreach { code =>
      val throttled: String => FetchedPage = url => throw new HttpStatusException(code, "GET", url, None)
      (the [HttpStatusException] thrownBy RosterSourceReader.read(throttled)(venue)).code shouldBe code
      RosterSourceReader.isThrottle(new HttpStatusException(code, "GET", venue.sourceUrl, None)) shouldBe true
    }
    RosterSourceReader.isThrottle(new HttpStatusException(500, "GET", venue.sourceUrl, None)) shouldBe false
    RosterSourceReader.isThrottle(new IllegalStateException("429")) shouldBe false
  }

  "the audited venues of a country" should "be the scrapers' venues whose source page names a town, each filed under a city of the country with that city's centre as its hub" in {
    val today   = java.time.LocalDate.of(2026, 9, 23)
    val catalog = new services.cinemas.CinemaScraperCatalog(new clients.tools.FakeHttpFetch("does-not-exist"), models.VenueClock.fixedOn(today), tools.SpecClock.Pinned)
    val cities  = models.Country.Poland.cities
    val venues  = RosterSourceReader.venuesOf(cities, city => catalog.byCity.getOrElse(city, Nil))
    venues should not be empty
    venues.map(_.sourceUrl).foreach(url => VenueSourcePage.forUrl(url) should not be empty)
    venues.map(_.citySlug).toSet.subsetOf(cities.map(_.slug).toSet) shouldBe true
    venues.foreach(_.hub should not be empty)
  }
}
