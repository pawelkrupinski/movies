package models

import java.util.Locale
import play.api.libs.json.{JsObject, Json}
import scala.io.Codec
import scala.util.Using

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.Inspectors.forAll
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/**
 * The `Country` spine: the scope above `City`. Locks in that Poland is the
 * default country, keeps its original database name (`kinowo`, so the existing
 * prod deployment is byte-identical), owns exactly today's city list, and that
 * the DB name is DERIVED from the country with an explicit `MONGODB_DB` still
 * winning — the single source of truth that replaces the scattered
 * `getOrElse("kinowo")` fallbacks.
 */
class CountrySpec extends AnyFlatSpec with Matchers {

  "Country.byCode" should "resolve pl/uk/de/us case-insensitively and reject unknown codes" in {
    thePoint {
      Country.byCode("pl") shouldBe Some(Country.Poland)
      Country.byCode("PL") shouldBe Some(Country.Poland)
      Country.byCode("  pl ") shouldBe Some(Country.Poland)
      Country.byCode("uk") shouldBe Some(Country.UnitedKingdom)
      Country.byCode("UK") shouldBe Some(Country.UnitedKingdom)
      Country.byCode("de") shouldBe Some(Country.Germany)
      Country.byCode("DE") shouldBe Some(Country.Germany)
      Country.byCode("us") shouldBe Some(Country.UnitedStates)
      Country.byCode("US") shouldBe Some(Country.UnitedStates)
      Country.byCode("es") shouldBe Some(Country.Spain)
      Country.byCode("ES") shouldBe Some(Country.Spain)
      Country.byCode("xx") shouldBe None
      Country.byCode("") shouldBe None
    }
  }

  "A KINOWO_COUNTRIES-style code list" should "resolve 'pl,uk,de,us,es' to all five countries, in order" in {
    // The exact contract each worker's KINOWO_COUNTRIES depends on
    // (WorkerMain.resolveCountries splits on comma and maps each via byCode).
    thePoint {
      "pl,uk,de,us,es".split(",").toList.flatMap(c => Country.byCode(c.trim)) shouldBe
        List(Country.Poland, Country.UnitedKingdom, Country.Germany, Country.UnitedStates, Country.Spain)
    }
  }

  "Country.versionTokens and voiceoverToken" should "be each country's OWN, with none borrowed from a sibling" in {
    // Every token here is what that country's scrapers emit, and only that. The
    // trap this pins is a DEFAULT: `voiceoverToken` was `"LEK"` unless overridden,
    // so Germany and Spain carried Poland's badge for months. Now it is abstract,
    // and this table is the one place every country's answer is written out —
    // including "nothing", which is the right answer for the Webedia markets.
    val expected = Map[Country, (Option[VersionTokens], Option[String])](
      Country.Poland        -> (Some(VersionTokens("NAP", "DUB")),   Some("LEK")),
      Country.UnitedKingdom -> (Some(VersionTokens("SUB", "DUB")),   Some("LEC")),
      Country.Germany       -> (Some(VersionTokens("OmU", "DF")),    None),
      Country.UnitedStates  -> (Some(VersionTokens("SUB", "DUB")),   Some("LEC")),
      Country.Spain         -> (Some(VersionTokens("VOSE", "DOB")),  None),
    )
    thePoint {
      expected.keySet shouldBe Country.all.toSet
      forAll(Country.all) { country =>
        withClue(s"${country.code}: ") {
          (country.versionTokens, country.voiceoverToken) shouldBe expected(country)
        }
      }
    }
  }

  "Country.UnitedKingdom" should "be an English, Filmweb-free deployment (Flicks-sourced) on its own database" in {
    thePoint {
      Country.UnitedKingdom.code shouldBe "uk"
      Country.UnitedKingdom.mongoDb shouldBe "kinowo_uk"
      Country.UnitedKingdom.filmwebEnabled shouldBe false
      Country.UnitedKingdom.language.toLanguageTag shouldBe "en-GB"
      Country.UnitedKingdom.brandName shouldBe "Showtimes"   // "Kinowo" is Polish-only
      Country.UnitedKingdom.cities shouldBe City.ukCities
      Country.UnitedKingdom.cities.map(_.slug) should contain allOf ("london", "manchester", "birmingham")
    }
  }

  // Rechecked 2026-10-12: three closed with no reopening on the calendar (Watermans,
  // Apr 2024; Palace Devizes, since 2021; Belmont, Oct 2022, only "targeted" for late
  // 2027) and two never were public cinemas (Blyth's Phoenix is a live theatre,
  // Heckfield Place a hotel's screening room for guests). Rich Mix only paused, so it stays.
  // Rechecked 2026-12-07: Chalmers Alloa Cinema closed for good (Alloa Cinema Ltd SC574010
  // dissolved 28 Jan 2025 per Companies House; Cinema Treasures lists it closed; its site is an
  // empty "Loading..." shell). The other flicks-sourced venues triaged as sourceless stay: none
  // had a dated permanent-closure source (Fuse Prudhoe says "closing for the foreseeable future").
  it should "list none of the UK venues that closed or never were public cinemas" in {
    val names = Country.UnitedKingdom.cities.flatMap(_.cinemas).map(_.displayName).toSet
    thePoint {
      names intersect Set("Watermans Art Centre Brentford", "Palace Cinema Devizes", "Belmont Filmhouse",
        "Phoenix Cinema Blyth", "The Assembly at Heckfield Place", "Chalmers Alloa Cinema") shouldBe empty
      names should contain ("Rich Mix Shoreditch")
    }
  }

  "Country.UnitedKingdom.cities" should "be London and every generated town and cluster page" in {
    thePoint {
      City.ukCities.head shouldBe London
      City.ukCities.tail shouldBe City.ukPages
      City.ukCities should have size (UkPages.rows.size + 1)
      City.ukCities.map(_.slug) should contain allOf ("norwich", "manchester", "peterhead")
    }
  }

  "Country.Germany" should "be a German, Filmweb-free deployment (Filmstarts-sourced) on its own database" in {
    thePoint {
      Country.Germany.code shouldBe "de"
      Country.Germany.mongoDb shouldBe "kinowo_de"
      Country.Germany.filmwebEnabled shouldBe false
      Country.Germany.language.toLanguageTag shouldBe "de-DE"
      Country.Germany.brandName shouldBe "Showtimes"   // any non-Polish deployment
      Country.Germany.cities shouldBe City.germanCities
      // The full data-driven roster — Filmstarts', and the cinemas only Cineamo or kinoheld
      // list: 445 town and cluster pages (German slugs — muenchen, koeln, …; see
      // GermanPagesSpec and data/germany/).
      Country.Germany.cities should have size 445
      Country.Germany.cities.map(_.slug) should contain allOf ("berlin", "muenchen", "koeln", "hamburg", "frankfurt-am-main")
      // Every page carries cinemas; the roster totals 1,537 venues.
      Country.Germany.cities.flatMap(_.cinemas).size shouldBe 1537
    }
  }

  "Country.UnitedStates" should "be an English, Filmweb-free deployment (Flicks-sourced) on its own database" in {
    thePoint {
      Country.UnitedStates.code shouldBe "us"
      Country.UnitedStates.mongoDb shouldBe "kinowo_us"
      Country.UnitedStates.filmwebEnabled shouldBe false
      Country.UnitedStates.language.toLanguageTag shouldBe "en-US"
      Country.UnitedStates.brandName shouldBe "Showtimes"   // "Kinowo" is Polish-only
      Country.UnitedStates.cities shouldBe City.usCities
    }
  }

  "Country.UnitedStates.cities" should "be one city per town or cluster page, the state being only how you find one" in {
    // A major city (100,000+) with only its own venues, a town of three or more, or
    // a cluster of small towns a short drive apart — `data/us/scripts/build_pages.py`.
    // A state is a `CityGroup`; its name is a page only where a TOWN has it
    // (California, Maryland), never the state's listing.
    thePoint {
      Country.UnitedStates.cities should have size 1995
      Country.UnitedStates.cities.map(_.slug) should contain allOf (
        "los-angeles", "new-york", "houston", "washington", "san-juan", "naples")
      Country.UnitedStates.bySlug.get(CitySlug("texas")) shouldBe None
      // Every place carries venues, and the roster totals 4,999 (5,031 less one feedless venue, the
      // closed Alamo Drafthouse Naples and the 30 closures retired 2026-10-12). That corpus is ~6x the
      // UK's, the fact that drives the US worker's 840-minute cadence rather than the UK's 420 (a ~10h
      // sweep has to fit inside its own cadence).
      all(Country.UnitedStates.cities.map(_.cinemas.size)) should be > 0
      Country.UnitedStates.cities.flatMap(_.cinemas).size shouldBe 4999
    }
  }

  /** Every place in `group` in its country's own collation — the order a reader
   *  scanning an opened heading needs it in. */
  private def sortedUnder(group: CityGroup, languageTag: String): org.scalatest.Assertion = {
    val collator = java.text.Collator.getInstance(Locale.forLanguageTag(languageTag))
    val names    = group.cities.map(_.labels.nominative)
    names shouldBe names.sortWith((a, b) => collator.compare(a, b) < 0)
  }

  "Country.cityGroups" should "group the US by state" in {
    thePoint {
      Country.UnitedStates.cityGroups should have size 55
      // The groups partition the country's cities — a metro reachable from no
      // state heading is a metro nobody can find.
      Country.UnitedStates.cityGroups.flatMap(_.allCities) should contain theSameElementsAs
        Country.UnitedStates.cities
      Country.UnitedStates.cityGroups.map(_.label) should contain allOf ("California", "Texas", "Alaska")
      Country.UnitedStates.cityGroups.find(_.label == "California").get
        .cities.map(_.labels.nominative) should contain ("Los Angeles")
      // One level: a state holds pages, not sub-groups.
      Country.UnitedStates.cityGroups.flatMap(_.groups) shouldBe empty
    }
  }

  it should "order the places inside a group alphabetically, which is how a reader searches one" in {
    // `UsRoster.places` is biggest-city-first, the right order for a list you
    // read the top of. A group you OPEN is a list you scan for a name you already
    // know, and the alphabet is the only order that says where to look.
    val california = Country.UnitedStates.cityGroups.find(_.label == "California").get
    california.cities.map(_.labels.nominative).head shouldBe "Alhambra area"
    // …and it really is not the roster's order: Los Angeles is the state's biggest
    // page and leads the roster. It is well down the list, which is the whole point.
    california.cities.maxBy(_.cinemas.size).labels.nominative shouldBe "Los Angeles"
    california.cities.map(_.labels.nominative).indexOf("Los Angeles") should be > 3

    forAll(Country.UnitedStates.cityGroups)(sortedUnder(_, "en-US"))
    forAll(Country.Germany.cityGroups)(sortedUnder(_, "de-DE"))
    forAll(Country.UnitedKingdom.cityGroups.flatMap(_.groups))(sortedUnder(_, "en-GB"))

    // The STATES themselves are alphabetical too — by the roster's own slug
    // order (`UsRosterSpec` pins that), NOT re-sorted through a Locale
    // Collator the way Germany's Bundesländer and the UK's counties are: a
    // collator weighs "Virgin Islands"' space against "Virginia"'s
    // continuing letter differently than plain string order does, and would
    // silently swap the two.
    val usStateSlugs = Country.UnitedStates.cityGroups.map(_.slug)
    usStateSlugs shouldBe usStateSlugs.sorted

    // Collated, not code-point-ordered: Köln belongs under K-o, and a bare sort
    // files it after Krefeld because 'ö' outranks every letter.
    val nrw = Country.Germany.cityGroups.find(_.label == "Nordrhein-Westfalen").get
    val names = nrw.cities.map(_.labels.nominative)
    thePoint {
      names.indexOf("Köln") should be < names.indexOf("Krefeld")
    }
  }

  it should "group the UK by nation, then by county — the two levels above a town" in {
    Country.UnitedKingdom.cityGroups.map(_.label) shouldBe
      Seq("England", "Scotland", "Northern Ireland", "Wales", "Crown Dependencies")
    // A nation holds counties, never places directly.
    Country.UnitedKingdom.cityGroups.flatMap(_.cities) shouldBe empty
    // The two levels together partition the country's cities, exactly once each.
    Country.UnitedKingdom.cityGroups.flatMap(_.allCities) should contain theSameElementsAs
      Country.UnitedKingdom.cities
    Country.UnitedKingdom.cityGroups.flatMap(_.allCities).distinct should have size
      Country.UnitedKingdom.cities.size

    def nation(label: String): CityGroup =
      Country.UnitedKingdom.cityGroups.find(_.label == label).getOrElse(fail(s"no nation $label"))

    nation("England").allCities.map(_.slug)          should contain allOf ("london", "chester", "york", "liverpool")
    nation("Scotland").allCities.map(_.slug)         should contain allOf ("glasgow", "inverness", "lerwick")
    nation("Wales").allCities.map(_.slug)            should contain allOf ("cardiff", "bangor-gwynedd", "newport")
    nation("Northern Ireland").allCities.map(_.slug) should contain allOf ("belfast", "lisburn", "londonderry")
    nation("Crown Dependencies").allCities.map(_.slug) should contain theSameElementsAs
      Seq("st-peter-port", "douglas", "st-helier")

    // The county is the level a visitor knows a town by: Cardiff beside Swansea
    // in Glamorgan, Leeds beside Bradford in West Yorkshire.
    val glamorgan = nation("Wales").groups.find(_.label == "Glamorgan").getOrElse(fail("no Glamorgan"))
    glamorgan.cities.map(_.slug) should contain allOf ("cardiff", "swansea")
    // Counties are alphabetical under British collation BY WHAT THEY SHOW, and
    // nations are not — England leads by size. Sorting on the county name would
    // file Shetland's one page, Lerwick, under S, giving a list that reads out
    // of order.
    val collator = java.text.Collator.getInstance(Locale.forLanguageTag("en-GB"))
    val shown    = nation("Scotland").groups.map(_.displayLabel)
    shown shouldBe shown.sortWith((a, b) => collator.compare(a, b) < 0)
    shown should contain allOf ("Lerwick", "Glasgow", "Highland", "Tayside")

    // A NATION is never a place: nothing is served at `/scotland/`.
    Country.UnitedKingdom.cityGroups.map(group => CitySlug(group.slug)).flatMap(Country.UnitedKingdom.bySlug.get) shouldBe empty
    Country.UnitedKingdom.bySlug.get(CitySlug("west-midlands"))  shouldBe None
    Country.UnitedKingdom.bySlug.get(CitySlug("greater-london")) shouldBe None

    // A COUNTY's slug may be a place's too (`glasgow` is the county and the
    // city), the shape the US has, where the state "New York" holds a city of
    // that name. Harmless because nothing ROUTES a group slug: the picker links
    // `city.slug` and nothing else, which `LandingViewSpec` holds.
    val counties = Country.UnitedKingdom.cityGroups.flatMap(_.groups)
    thePoint {
      counties.find(_.label == "Glasgow").get.slug shouldBe "glasgow"
    }
  }

  it should "group Germany by Bundesland, from the roster's own field" in {
    // 16 Länder over 436 pages, and the grouping is DATA — `pages.json` carries
    // each page's `bundesland`, so a re-harvest re-groups the picker instead of
    // drifting from a hand-kept list.
    Country.Germany.cityGroups should have size 16
    Country.Germany.cityGroups.map(_.label) should contain allOf (
      "Bayern", "Nordrhein-Westfalen", "Sachsen-Anhalt", "Saarland")
    // The city-states are the Land, not the crawl's "Berlin (Land)" spelling,
    // which only ever existed to tell it from the city on a Filmstarts page.
    Country.Germany.cityGroups.map(_.label) should contain allOf ("Berlin", "Bremen", "Hamburg")
    all(Country.Germany.cityGroups.map(_.label)) should not include "(Land)"

    Country.Germany.cityGroups.flatMap(_.allCities) should contain theSameElementsAs Country.Germany.cities
    Country.Germany.cityGroups.flatMap(_.groups) shouldBe empty
    val deCollator = java.text.Collator.getInstance(Locale.forLanguageTag("de-DE"))
    val deShown    = Country.Germany.cityGroups.map(_.displayLabel)
    deShown shouldBe deShown.sortWith((a, b) => deCollator.compare(a, b) < 0)

    def land(label: String): Seq[String] =
      Country.Germany.cityGroups.find(_.label == label).get.cities.map(_.slug.value)
    thePoint {
      land("Bayern")              should contain allOf ("muenchen", "nuernberg", "augsburg")
      land("Nordrhein-Westfalen") should contain allOf ("koeln", "dortmund", "muenster")
      // A Land is a heading, never a page.
      Country.Germany.bySlug.get(CitySlug("bayern")) shouldBe None
    }
  }

  it should "file a German page by its own coordinates where the crawl mis-filed it" in {
    // The Filmstarts lander page a venue was crawled under is wrong for some:
    // Münster's are filed under Hessen, Dorsten's under Berlin. A page's Land is
    // its anchor town's, read off the town's coordinates (`build_pages.py`) —
    // Westphalian Münster (51.96N), not the Hessian village near Darmstadt;
    // Dorsten, on Marl's page, in the Ruhr.
    def landOf(slug: String): String =
      Country.Germany.cityGroups.find(_.cities.exists(_.slug.value == slug)).get.label
    thePoint {
      landOf("muenster") shouldBe "Nordrhein-Westfalen"
      landOf("marl")     shouldBe "Nordrhein-Westfalen"
      landOf("rheine")   shouldBe "Nordrhein-Westfalen"
      landOf("cuxhaven") shouldBe "Niedersachsen"
    }
  }

  it should "keep every node either a list of places or a list of groups, never both" in {
    // `_pickerPane` lists a region's places and then its subgroups, so a node
    // holding both would emit two separate alphabetical runs under one heading —
    // and `CountrySpec`'s ordering guards read only `cities`, so they would not
    // see it. No country builds such a node today; this is what says so, and
    // fails on the change that first does.
    def nodes(c: Country): Seq[CityGroup] = c.cityGroups.flatMap(g => g +: g.groups)
    thePoint {
      forAll(Country.all.flatMap(nodes)) { g =>
        withClue(s"${g.label} holds ${g.cities.size} places AND ${g.groups.size} groups: ") {
          (g.cities.nonEmpty && g.groups.nonEmpty) shouldBe false
        }
      }
    }
  }

  "CityGroup.soleCity" should "collapse a group that stands exactly where its one city stands" in {
    def group(country: Country, slug: String): CityGroup =
      country.cityGroups.find(_.slug == slug).getOrElse(fail(s"no group $slug"))

    // The District of Columbia has one page, Washington: the picker links straight
    // there rather than offering a heading you open to find one row.
    group(Country.UnitedStates, "district-of-columbia").soleCity.map(_.slug) shouldBe Some("washington")

    // California is a way to FIND a place, never a place — even though one of
    // its towns carries its name (California, Maryland), it holds many.
    group(Country.UnitedStates, "california").soleCity shouldBe None
    // New York holds a city of its own name, and Buffalo and Rochester besides:
    // linking the heading straight through would bury them.
    group(Country.UnitedStates, "new-york").cities.map(_.slug) should contain ("new-york")
    group(Country.UnitedStates, "new-york").soleCity shouldBe None

    val england = Country.UnitedKingdom.cityGroups.find(_.label == "England").get
    def county(label: String): CityGroup = england.groups.find(_.label == label).getOrElse(fail(s"no $label"))
    // ANY county holding one place collapses onto it, whatever the two are
    // called — a heading you open to find a single row is a tap that buys
    // nothing. That is what keeps a two-level list readable.
    thePoint {
      county("Greater London").soleCity.map(_.slug) shouldBe Some("london")
      county("Bristol").soleCity.map(_.slug)        shouldBe Some("bristol")
      county("West Midlands").soleCity              shouldBe None   // Birmingham, Coventry, Dudley…

      // A collapsed county's own name is kept as a search alias where it differs,
      // so dropping the heading saves a tap without making the county unfindable.
      county("Greater London").collapsedAlias shouldBe Some("Greater London")
      // …and there is nothing to remember when the two names already agree.
      county("Bristol").collapsedAlias    shouldBe None
      county("Bristol").searchAliases     shouldBe empty

      // A nation is never a place.
      Country.UnitedKingdom.cityGroups.flatMap(_.soleCity) shouldBe empty
      // The same rule reaches Germany: a Land holding one page collapses onto it —
      // the city-states Hamburg and Berlin, which share their page's name.
      group(Country.Germany, "hamburg").soleCity.map(_.slug)  shouldBe Some("hamburg")
      group(Country.Germany, "berlin").soleCity.map(_.slug)   shouldBe Some("berlin")
      group(Country.Germany, "hamburg").collapsedAlias        shouldBe None
      Country.Germany.cityGroups.count(_.soleCity.isDefined)  shouldBe 2
      group(Country.Germany, "saarland").soleCity shouldBe None
      group(Country.Germany, "bayern").soleCity shouldBe None
    }
  }

  "Country.Spain" should "be a Spanish, Filmweb-free deployment (SensaCine-sourced) on its own database" in {
    thePoint {
      Country.Spain.code shouldBe "es"
      Country.Spain.mongoDb shouldBe "kinowo_es"
      Country.Spain.filmwebEnabled shouldBe false
      Country.Spain.language.toLanguageTag shouldBe "es-ES"
      Country.Spain.brandName shouldBe "Showtimes"   // "Kinowo" is Polish-only
      Country.Spain.cities shouldBe City.spanishCities
    }
  }

  "Country.Spain.cities" should "be Poland's shape of page, grouped by province" in {
    // Major cities, towns and clusters of towns (see SpanishPagesSpec), under the
    // 52 provinces they used to be.
    thePoint {
      Country.Spain.cities should have size 240
      Country.Spain.cityGroups should have size 52
      Country.Spain.cities.map(_.slug) should contain allOf ("madrid", "barcelona", "valencia", "las-palmas-de-gran-canaria")
      all(Country.Spain.cities.map(_.cinemas.size)) should be > 0
      Country.Spain.cities.flatMap(_.cinemas).size shouldBe 597   // SensaCine's 595, less 6 closed and 1 feedless, + the 9 Ocine venues it does not list
    }
  }

  it should "own its slugs: Spain's Toledo is /es/toledo/ whatever the US has" in {
    // Toledo was `/toledo-castilla-la-mancha/` while the US held `/toledo/` in one global
    // namespace; that URL is published, so it 301s to the bare one.
    thePoint {
      Country.Spain.bySlug(CitySlug("toledo")).labels.nominative shouldBe "Toledo y alrededores"
      Country.UnitedStates.bySlug(CitySlug("toledo")).country shouldBe Country.UnitedStates
      Country.Spain.renamedSlugs.get(CitySlug("toledo-castilla-la-mancha")) shouldBe Some("toledo")
    }
  }

  "Spanish pages" should "carry their own time zone, so the Canaries are not on peninsular time" in {
    // Spain has TWO zones, which is why a Spanish `RosterPlace` carries one per place like
    // a US one rather than one per country like Germany's. An hour is enough to
    // move a day boundary, so a Canary venue's late showing would otherwise fall on
    // the wrong day.
    def zoneOf(slug: String) = Country.Spain.bySlug(CitySlug(slug)).zoneId.getId
    thePoint {
      zoneOf("madrid")                 shouldBe "Europe/Madrid"
      zoneOf("barcelona")              shouldBe "Europe/Madrid"
      zoneOf("las-palmas-de-gran-canaria") shouldBe "Atlantic/Canary"
      zoneOf("santa-cruz-de-tenerife") shouldBe "Atlantic/Canary"
    }
  }

  "US places" should "carry their own time zone rather than one national default" in {
    // Unlike Germany (one Europe/Berlin for every page), the US spans six zones,
    // so `UsPage` takes the zone per place. A single national default would put
    // California's day boundary three hours early. A page carries its OWN zone,
    // resolved from its venues' coordinates — not its state's predominant one,
    // which is a different answer for a page on the far side of a boundary.
    def zoneOf(slug: String) =
      Country.UnitedStates.cities.find(_.slug.value == slug).get.zoneId.getId
    thePoint {
      zoneOf("los-angeles") shouldBe "America/Los_Angeles"
      zoneOf("new-york")    shouldBe "America/New_York"
      zoneOf("houston")     shouldBe "America/Chicago"
      zoneOf("honolulu")    shouldBe "Pacific/Honolulu"
      zoneOf("phoenix")     shouldBe "America/Phoenix"   // no DST, deliberately its own
      zoneOf("knoxville")   shouldBe "America/New_York"  // Tennessee's is Central
      zoneOf("el-paso")     shouldBe "America/Denver"    // Texas's is Central
    }
  }

  "Every modelled cinema display name" should "be globally unique across all five countries" in {
    // displayName is the WIRE KEY every per-cinema slot is stored under
    // (`movie_slots`, `screenings`, the embedded `sourceData` map) and
    // `Source.byDisplayName` is a plain `toMap` — so two venues sharing a name
    // silently collapse to whichever is built LAST, and the loser's stored slots
    // read back as the WINNER's. Adding ~4,250 US venues is far and away the
    // largest chance this repo has had to introduce such a collision.
    val names = City.all.flatMap(_.cinemas).map(_.displayName)
    val dupes = names.groupBy(identity).collect { case (n, xs) if xs.sizeIs > 1 => n }
    thePoint {
      dupes shouldBe empty
    }
  }

  // Four venues were DELISTED by Filmstarts: every scrape got HTTP 404 for
  // `/kinoprogramm/kino/<id>/`, burning retries on every cycle and showing users a
  // cinema that no longer exists. Checked 2026-07-31 against Filmstarts' own
  // exhaustive city/state listings — none has been re-issued under a new id, and a
  // live-but-idle venue returns 200 with `no.showtime.error`, never 404, so a 404
  // means deletion rather than a quiet season:
  //   A0743 Kino Kiste (Berlin-Hellersdorf) — closed 31.12.2025
  //   G01C9 Inselkino Baltrum — no operator; the Gemeinde is advertising for one
  //   A2843 Heppel - Ettlich (München) — venue open, but as a Kleinkunst stage
  //   A2165 Kino Babenhausen — hall alive for theatre, no cinema programme
  // NOTE: do NOT re-point Heppel to A1575 "Neues Rottmann" — that is a different
  // operating cinema, not a rename.
  // Retired later, same evidence (404 on Filmstarts, venue gone):
  //   A1560 Mephisto Augsburg — closed end of January 2026 (ARB Kino GmbH
  //         insolvency); the Staatstheater takes the hall over as a stage.
  //         Mephisto Ulm (A1559) is a separate, still-listed venue.
  // Retired 2026-09-26, each 404ing since 2026-08-31 and confirmed closed:
  //   A0908 Kino Deutsches Haus (Munster) — hall now a hotel event room
  //   A0680 Kino Idstein — closed 2020, no successor
  //   A2708 Kino im Badehaus Masserberg — NOT closed (2026-10-12 recheck): the same
  //         venue is rostered as kinoheld:1372, so it is retired as that one's duplicate
  //   A1688 Lichtwerk (Schmallenberg) — public cinema closed 2006
  //   A0613 Hof-Theater (Sigmaringen) — closed 2015 over fire safety
  //   A0119 Burgtheater Gummersbach — moved into the SEVEN Kinocenter (A2912), a duplicate
  //   A0100 Kino Center (Friedberg) — closed 2018, building demolished
  //   A0726 Kulturhaus Gotha — no cinema use; its own /kino page is gone
  //   A1547 Löwen-Lichtspiele Kenzingen — closed 12.12.2021; re-add if the town's
  //         planned reopening happens
  //   A1824 Kinomobil Besigheim — Filmstarts re-listed it as A0793, already rostered
  // Most of that day's other 404s are cinemas still running that Filmstarts
  // dropped (kino.de / kino-zeit list them) — not closures, so they stay.
  // city-coords.json put "Frankfurt (Oder)" at Frankfurt am Main's coordinates, so
  // clustering filed its CineStar under Frankfurt am Main, 450 km from the cinema.
  it should "list CineStar Frankfurt (Oder) under Frankfurt an der Oder, not Frankfurt am Main" in {
    val cinestar = Cinema.byDisplayName("CineStar Frankfurt (Oder)")
    thePoint {
      City.forCinema(cinestar).map(_.slug) shouldBe Some("frankfurt-an-der-oder")
    }
  }

  // data/<country>/retired.json is the one list of venues a country has retired
  // (closed, duplicate, feedless), with the evidence for each. The generators drop
  // those ids; this catches a roster that was edited or regenerated around them.
  private def retiredIds(country: String): Set[String] =
    Using.resource(scala.io.Source.fromFile(s"data/$country/retired.json")(using Codec.UTF8)) { source =>
      Json.parse(source.mkString).as[JsObject].keys.toSet
    }

  "Every data-driven roster" should "carry none of the venues its country retired" in {
    val retired = Seq(
      "germany" -> GermanRoster.theaterIdByCinema.values.map(_.value).toSet,
      "spain"   -> SpanishRoster.theaterIdByCinema.values.map(_.value).toSet,
      "us"      -> UsRoster.flicksSlugByCinema.values.map(_.value).toSet)
    thePoint {
      forAll(retired) { case (country, rostered) =>
        val listed = retiredIds(country)
        listed should not be empty
        rostered intersect listed shouldBe empty
      }
    }
  }

  // A venue Filmstarts stopped listing under one id while another id we roster still
  // serves it is a DUPLICATE, not a closure: "closed" would tell the closure sweep, and a
  // reader of retired.json, that a cinema selling tickets is gone.
  it should "retire a venue whose live twin is rostered as that twin's duplicate, not as closed" in {
    val retired = Using.resource(scala.io.Source.fromFile("data/germany/retired.json")(using Codec.UTF8)) { source =>
      Json.parse(source.mkString).as[JsObject]
    }
    val rostered = GermanRoster.venueKeyByCinema.values.toSet
    thePoint {
      Seq("A2708" -> "kinoheld:1372", "A0119" -> "A2912").foreach { case (gone, twin) =>
        withClue(s"$gone: ") {
          (retired \ gone \ "reason").as[String] shouldBe "duplicate"
          rostered should contain (twin)
        }
      }
    }
  }

  it should "keep a closed venue's successor when the retired one moved" in {
    // Yelmo left Vialia Albacete (retired) for Imaginalia, which stays.
    thePoint {
      Country.Spain.cities.flatMap(_.cinemas).map(_.displayName) should contain ("Yelmo Cines Imaginalia")
    }
  }

  "Country.Poland" should "keep the original kinowo database and Filmweb enabled" in {
    thePoint {
      Country.default shouldBe Country.Poland
      // Renaming this to kinowo_pl would orphan the live prod database.
      Country.Poland.mongoDb shouldBe "kinowo"
      Country.Poland.filmwebEnabled shouldBe true
      Country.Poland.language.toLanguageTag shouldBe "pl-PL"
      Country.Poland.brandName shouldBe "Kinowo"   // the brand keeps its Polish name at home
    }
  }

  "Every city of every country" should "list at least one cinema — a city whose last one retired is removed, its slug redirected" in {
    thePoint {
      forAll(Country.all) { country =>
        country.cities.filter(_.cinemas.isEmpty).map(_.slug) shouldBe empty
      }
    }
  }

  "Every country" should "map to a distinct database (no two share one db)" in {
    val dbs = Country.all.map(_.mongoDb)
    thePoint {
      dbs.distinct.size shouldBe dbs.size
    }
  }

  "Country.Poland.cities" should "be exactly today's Polish city list; City.all is the union across countries" in {
    thePoint {
      Country.Poland.cities shouldBe City.polishCities
      // City.all is the concatenation of every country's list (PL + UK + DE + US + ES).
      City.all should contain theSameElementsAs
        (City.polishCities ++ City.ukCities ++ City.germanCities ++ City.usCities ++ City.spanishCities)
      Country.all.flatMap(_.cities) should contain theSameElementsAs City.all
    }
  }

  "Country.of and City.country" should "reverse-map each city back to its own country" in {
    thePoint {
      Country.of(Poznan) shouldBe Country.Poland
      Warszawa.country shouldBe Country.Poland
      London.country shouldBe Country.UnitedKingdom
      Country.Germany.bySlug(CitySlug("berlin")).country shouldBe Country.Germany
      Country.UnitedStates.bySlug(CitySlug("los-angeles")).country shouldBe Country.UnitedStates
      Country.Spain.bySlug(CitySlug("barcelona")).country shouldBe Country.Spain
      // Every city belongs to exactly the country whose list contains it.
      City.all.foreach(c => Country.of(c).cities should contain(c))
    }
  }

  "A country's scoped views" should "scope to that country's own cities, a strict subset of the global views" in {
    thePoint {
      Country.Poland.bySlug.get(CitySlug("poznan")) shouldBe Some(Poznan)
      Country.Poland.bySlug.get(CitySlug("sopot")) shouldBe None
      Country.Poland.bySlug.get(CitySlug("london")) shouldBe None            // London is a UK city
      Country.UnitedKingdom.bySlug.get(CitySlug("london")) shouldBe Some(London)
      Country.Poland.allSorted.toSet shouldBe City.polishCities.toSet
      Country.UnitedKingdom.allSorted.toSet shouldBe City.ukCities.toSet         // the full UK roster
      Country.UnitedKingdom.allSorted.head.labels.nominative shouldBe "Aberdeen"   // English collation A→Z
      Country.UnitedKingdom.allSorted.last.labels.nominative shouldBe "York"
      Country.Poland.allJson should include("poznan")
      Country.Poland.allJson should not include "london"
    }
  }

  "A bare slug" should "go to its old owner, else the one country that has it, else the first in country order" in {
    def owner(slug: String) = Country.bareSlugTarget(CitySlug(slug)).map(t => t.country.code -> t.tableChangedAnswer)
    // 1. The old owner, though the UK has a York page now and comes first: the table
    //    changed the answer.
    thePoint {
      owner("york") shouldBe Some("us" -> true)
      owner("boston") shouldBe Some("us" -> true)
      // The UK's retired county pages were live UK slugs (the US's Somerset, Kentucky
      // and Kent, Washington had qualified slugs then) — the UK either way.
      owner("somerset") shouldBe Some("uk" -> false)
      owner("kent") shouldBe Some("uk" -> false)
      owner("poznan") shouldBe Some("pl" -> false)
      // 2. New on this branch, one country: Harrogate is a UK page and nothing else's.
      LegacySlugOwners.owners.get("harrogate") shouldBe None
      owner("harrogate") shouldBe Some("uk" -> false)
      // 3. New, several: Leeds is a UK page and a US one — the first in country order.
      LegacySlugOwners.owners.get("leeds") shouldBe None
      Country.UnitedStates.resolve(CitySlug("leeds")) should not be empty
      owner("leeds") shouldBe Some("uk" -> false)
      owner("atlantis") shouldBe None
    }
  }

  it should "only ever be sent by the old-owner table to a country that still answers to it" in {
    val lost = LegacySlugOwners.owners.filter { case (slug, code) =>
      Country.byCode(code).flatMap(_.resolve(CitySlug(slug))).isEmpty
    }
    lost shouldBe empty
    // The entries that change an answer are the ones the drop rule waits on.
    val changing = LegacySlugOwners.owners.keys.filter(s => Country.bareSlugTarget(CitySlug(s)).exists(_.tableChangedAnswer))
    info(s"${changing.size} of ${LegacySlugOwners.owners.size} entries change the answer")
    thePoint {
      changing.size should (be > 0 and be < 100)
      Country.switchable.map(_.code).toSet should contain allElementsOf LegacySlugOwners.owners.values.toSet
    }
  }

  "Country.switchable" should "list every deployed country (webUrl defined), Poland first" in {
    // The navbar country <select> iterates this, in this order.
    thePoint {
      Country.switchable shouldBe
        Seq(Country.Poland, Country.UnitedKingdom, Country.Germany, Country.UnitedStates, Country.Spain)
      Country.Poland.webUrl shouldBe Some("https://kinowo.net")
      Country.UnitedKingdom.webUrl shouldBe Some("https://showtimes.cc/uk")
      Country.Germany.webUrl shouldBe Some("https://showtimes.cc/de")
      Country.UnitedStates.webUrl shouldBe Some("https://showtimes.cc/us")
      Country.Spain.webUrl shouldBe Some("https://showtimes.cc/es")
      // Being switchable is the ONE flag that adds a country to the navbar
      // <select>, the debug ?country= switcher and the /api/catalog mobile
      // endpoint — all three iterate this, so nothing else enumerates them.
      Country.switchable should contain (Country.UnitedStates)
      // Every switchable country carries a host (no trailing slash) and a label.
      Country.switchable.foreach { c =>
        c.webUrl.get should (startWith("https://") and not endWith "/")
        c.displayName should not be empty
      }
    }
  }

  "A country's share-preview (Open Graph) identity" should "carry its own host origin and home-montage filename" in {
    // The `/` landing card and the default og:image are built from these, so a
    // UK deployment previews off uk.showtimes.cc with an English montage
    // (og-home-uk.jpg) instead of Poland's kinowo.net / og-home.jpg.
    thePoint {
      Country.Poland.ogOrigin shouldBe "https://kinowo.net"
      Country.Poland.homeOgImage shouldBe "og-home.jpg"                    // the default keeps the unsuffixed asset
      Country.UnitedKingdom.ogOrigin shouldBe "https://showtimes.cc/uk"
      Country.UnitedKingdom.homeOgImage shouldBe "og-home-uk.jpg"
      // Germany previews off its own base, with a per-code montage name.
      Country.Germany.ogOrigin shouldBe "https://showtimes.cc/de"
      Country.Germany.homeOgImage shouldBe "og-home-de.jpg"
    }
  }

  "Country.shareHost" should "be the bare domain each country's share cards are stamped with" in {
    // Drawn into every Open Graph PNG. It used to be the literal "kinowo.fly.dev"
    // in the renderer, so UK and German cards advertised the Polish host.
    thePoint {
      Country.Poland.shareHost shouldBe "kinowo.net"
      Country.UnitedKingdom.shareHost shouldBe "showtimes.cc/uk"
      Country.Germany.shareHost shouldBe "showtimes.cc/de"
      Country.all.foreach(c => c.shareHost should not startWith "http")
    }
  }

  "DeploymentOrigins.isApexHost" should "recognise the brand domain, in every spelling, and nothing else" in {
    thePoint {
      DeploymentOrigins.isApexHost("showtimes.cc") shouldBe true
      DeploymentOrigins.isApexHost("www.showtimes.cc") shouldBe true
      DeploymentOrigins.isApexHost("SHOWTIMES.CC") shouldBe true
      DeploymentOrigins.isApexHost("showtimes.cc:9000") shouldBe true
      DeploymentOrigins.isApexHost("kinowo.net") shouldBe false
      DeploymentOrigins.isApexHost("localhost") shouldBe false
      // A lookalike domain that merely ENDS with the apex must not match.
      DeploymentOrigins.isApexHost("notshowtimes.cc") shouldBe false
    }
  }

  "Country.servesApex" should "be answered only by the deployment mounted at the root" in {
    // The brand domain is now ALSO the host every Showtimes country's own pages
    // arrive on (`showtimes.cc/uk/kent/`), so the host alone no longer says
    // "front door". Only the country mounted at `/` has a `/` that isn't
    // already a country's landing — matching on the UK deployment would replace
    // its homepage with a country picker.
    thePoint {
      Country.Poland.servesApex("showtimes.cc") shouldBe true
      Country.Poland.servesApex("www.showtimes.cc") shouldBe true
      Country.Poland.servesApex("showtimes.cc:9000") shouldBe true
      Country.UnitedKingdom.servesApex("showtimes.cc") shouldBe false
      Country.Germany.servesApex("showtimes.cc") shouldBe false
      Country.UnitedStates.servesApex("showtimes.cc") shouldBe false
      Country.Spain.servesApex("showtimes.cc") shouldBe false
      // A country's own domain is never the front door either.
      Country.Poland.servesApex("kinowo.net") shouldBe false
    }
  }

  "A country's mount point" should "be the root for the country that owns its domain and a code segment for the rest" in {
    // ONE setting drives Play's `play.http.context`, the session/flash cookie
    // paths and every reverse route; the deployments differ only here.
    thePoint {
      Country.Poland.pathPrefix shouldBe ""
      Country.Poland.mountPath shouldBe "/"
      Country.UnitedKingdom.pathPrefix shouldBe "/uk"
      Country.UnitedKingdom.mountPath shouldBe "/uk/"
      Country.Germany.mountPath shouldBe "/de/"
      Country.UnitedStates.mountPath shouldBe "/us/"
      Country.Spain.mountPath shouldBe "/es/"
      // The origin is the bare host — the prefix is the only thing that differs
      // between the four Showtimes countries.
      Country.UnitedKingdom.webOrigin shouldBe Some("https://showtimes.cc")
      Country.Germany.webOrigin shouldBe Some("https://showtimes.cc")
      Country.UnitedStates.webOrigin shouldBe Some("https://showtimes.cc")
      Country.Spain.webOrigin shouldBe Some("https://showtimes.cc")
      Country.Poland.webOrigin shouldBe Some("https://kinowo.net")
      // Every mount point is absolute and slash-terminated: Play rejects a
      // context that does not start with "/", and the trailing slash is what
      // keeps the landing at `/uk/` rather than `/uk`.
      Country.all.foreach { c =>
        c.mountPath should (startWith("/") and endWith("/"))
        c.pathPrefix should not endWith "/"
      }
    }
  }
}
