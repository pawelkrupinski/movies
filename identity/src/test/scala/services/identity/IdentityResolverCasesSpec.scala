package services.identity

import services.titles.rules.TitleRuleKey
import services.identity.measures.{Measure, Evidence, EvidenceNode, FallbackIds, Film, IdentityMeasures, Listing, ListingShape, MeasuredListing, MultiFilmBill, Resolution, ResolverDecision, TmdbReleaseDates}
import services.titles.billing.BillingParse

import models.{CharlieMonroe, Cinema, CinemaCityKinepolis, CinemaCityKorona, CinemaCityPoznanPlaza, CinemaCityWroclavia, Helios, HeliosAlejaBielany, HeliosMagnolia, KinoApollo, KinoBulgarska, KinoCytadela, KinoDKFRumcajs, KinoMikro, KinoMuza, KinoOaza, KinoPalacowe, Kinoteka, ListingKey, Multikino, MultikinoPasazGrunwaldzki, Rialto, StacjaFalenica, TmdbId, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import Measure.Category
import services.identity.vocabulary.{Answer, CandidateQuery, CatalogueId, CatalogueSources, Hit, Pin, PinClaim, PinConstraints, ScreeningDays, TitleDecorations}
import ratchets.testsupport.ThePoint.thePoint
/**
 * The resolver on hand-built families shaped like historical incidents. The film database is a
 * small table; each case asserts only what the evidence decides. The cases are TEST LABELS: no
 * title, venue or film below reaches the resolver as a rule.
 */
class IdentityResolverCasesSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val weights    = IdentityCalibration.fromResource("services/identity/test-calibration.json").get
  import FilmTable.{F, listing}

  // The films and listings several cases read their incident's table from.
  private val leonasInstinto  = F(1651192, "Leonas, el instinto más salvaje", 2026, "Juan Manuel Cotelo", 94, 2)
  private val leonasListings  = Seq(Multikino, Helios).map(listing(_, "Leonas", Some(2026), Some("Juan Manuel Cotelo"), Some(94)))
  private val lastWhaleSinger = F(677558, "The Last Whale Singer", 2025, "Reza Memari", 91, 5)
  private val vincentCredited = Seq(Multikino, Helios).map(listing(_, "Vincent. Legenda oceanu", Some(2025), Some("Reza Memari")))
  private val tonyFilms       = Seq(F(1329016, "Tony", 2026, "Matt Johnson", 106, 5), F(2, "Tony", 2003, "Someone Else", 90, 8))
  private val tonyDecorated   = Seq(Multikino, KinoMuza).map(listing(_, "Kino bez barier: Tony (AD + CC)", Some(2026), Some("Matt Johnson")))
  private val samsonFilms     = Seq(F(29993, "Samson i Dalila", 1949, "Cecil B. DeMille", 131, 20))
  private val samsonSeason    = listing(Multikino, "Samson i dalila | metropolitan opera: live in hd 2026/27")
  private val samsonBare      = Seq(Helios, KinoApollo).map(listing(_, "Samson i Dalila"))
  private val lalkaCredited   = Seq(Multikino, Helios, KinoApollo).map(listing(_, "Lalka", Some(2026), Some("Maciej Kawalski"), Some(162)))
  private val obcyReleasedInPoland = F(923171, "Obcy w domu", 1986, "", 0, 3, releaseCountries = Some("PL"))
  private val obcyNamesake    = F(56669, "Obcy w domu", 1989, "", 0, 1, releaseCountries = Some("CAUS"))
  /** TMDB's Royal Ballet & Opera and Metropolitan Opera 2026/27 season records. */
  private val seasonRecords   = CrossFamilyCorpora.SeasonRecords
  private def unitedStatesCinema = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.country == models.Country.UnitedStates)).get
  /** The Met's Carmen records: the 2010 Live in HD one (`director2010` its stage director), the 2019 revival and the 2024 one. */
  private def metCarmenRecords(director2010: String) = Seq(
    F(248042, "Bizet: Carmen", 2010, director2010, 166, 2, alternatives = Seq("The Metropolitan Opera - Bizet: Carmen"),
      released = Some(java.time.LocalDate.of(2010, 1, 15))),
    F(543711, "The Metropolitan Opera: Carmen", 2019, "Richard Eyre", 210, 3, released = Some(java.time.LocalDate.of(2019, 2, 2))),
    F(1143037, "The Metropolitan Opera: Carmen", 2024, "Carrie Cracknell", 225, 3, released = Some(java.time.LocalDate.of(2024, 1, 27))))

  private def resolve(listings: Seq[Listing], films: Seq[F]): Resolution =
    IdentityResolver.resolve(listings, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = weights))

  private def together(r: Resolution, a: Listing, b: Listing) = r.decisionOf(a.key) eq r.decisionOf(b.key)

  "A listing whose work matches a film's, under a translated subtitle" should "take that film when its director is the film's" in {
    // PL, Multikino's "Cirque du Soleil: Kurios - Gabinet osobliwości" (×38): the record is "Cirque du
    // Soleil: KURIOS - Cabinet des curiosités", same director. The pipeline searched the work and
    // took the hit its director verified — no wrong match among the 3,247 listings it decided that way.
    val films = Seq(F(558130, "Cirque du Soleil: KURIOS - Cabinet des curiosités", 2018, "Michel Laprise", 85, 3))
    val ls    = Seq(Multikino, Helios).map(v => listing(v, "Cirque du Soleil: Kurios - Gabinet osobliwości", director = Some("Michel Laprise"),
      runtime = Some(89)).copy(originalTitle = Some("Cirque du Soleil: KURIOS – Cabinet of Curiosities")))
    val r = shipped(ls, films)
    allTake(r, ls, 558130)
  }

  "A listing crediting another director than its search's only film" should "not take that film" in {
    // PL Kino Nowe Horyzonty's "Carmen" [2026] {Richard Eyre}: a search for the opera's name and the year returned only
    // "Carmen: Salzburger Festspiele 2026", whose director is not Eyre — the sole result took it at 99.4% all the same.
    val films = Seq(F(1740965, "Carmen: Salzburger Festspiele 2026", 2026, "Gabriela Carrizo", 0, 1))
    val l = listing(Multikino, "Carmen", Some(2026), Some("Richard Eyre"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe None)
  }

  it should "still take the one film carrying its very title" in {
    // PL Kino Parczew's "Tedi i magiczna lampa" {Josep Gatell, Manuel Bugue}: TMDB credits Enrique Gato
    val films = Seq(F(1187326, "Tedi i magiczna lampa", 2026, "Enrique Gato", 0, 5))
    val l = listing(Multikino, "Tedi i magiczna lampa", director = Some("Josep Gatell"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(1187326)))
  }

  "A title shaped as a franchise's marathon" should "be filed as a film's own once the model's own search found a film of that very title" in {
    // the owner, 2026-11-16: "Skid Row Marathon" (2017) -- the model's decision says so (ResolverDecision.filmTitled), the
    // agreement stage reads it there; "The Hunger Games Marathon" stays the saga's night, whatever the search found
    val films = Seq(F(478312, "Skid Row Marathon", 2017, "Mark Hayes", 87, 2), F(70160, "The Hunger Games", 2012, "Gary Ross", 142, 90),
      F(101299, "The Hunger Games: Catching Fire", 2013, "Francis Lawrence", 146, 80))
    val skidRow = listing(KinoMuza, "Skid Row Marathon")
    val saga    = listing(KinoOaza, "The Hunger Games Marathon")
    val r = resolve(Seq(skidRow, saga), films)
    withClue(r.decisionOf(skidRow.key).render)(r.decisionOf(skidRow.key).filmTitled shouldBe Set(skidRow.key))
    withClue(r.decisionOf(saga.key).render)(r.decisionOf(saga.key).filmTitled shouldBe empty)
  }

  "A listing that publishes only a film's work, without its subtitle" should "take the film when its director and year are the film's" in {
    // ES, three venues' "Leonas" (2026, Juan Manuel Cotelo, 94 min) is "Leonas, el instinto más
    // salvaje": the calibration read the bare title as a fragment of the record's.
    // TMDB ranks it fifth for "Leonas", below four other films of the word.
    val films = Seq(F(9101, "Leonas", 2019, "Ana Ruiz", 88, 40), F(9102, "Las leonas", 2021, "Pedro Gil", 101, 35),
      F(9103, "Leonas de Atlas", 2012, "Eva Sanz", 76, 30), F(9104, "Leonas del mar", 2008, "Luis Mora", 90, 25),
      leonasInstinto)
    val ls    = leonasListings
    val r = shipped(ls, films)
    allTake(r, ls, 1651192)
  }

  it should "take the film whose work is the original title the venue publishes, by its director and year" in {
    // DE, Goli Theater's "Ein Hund namens Quill" (2004, Yōichi Sai, 100 min), published as "Quill": TMDB's German
    // record is "Quill - Ein Freund für´s Leben", which TMDB's search does not return for either title (only the
    // director's filmography reaches it), so the title and original title read as overlap and fragment.
    val films = Seq(F(49258, "Quill - Ein Freund für´s Leben", 2004, "Yōichi Sai", 100, 0.6, searched = false),
      F(9201, "Quill", 2015, "Anna Berg", 12, 40))
    val l = listing(Multikino, "Ein Hund namens Quill", Some(2004), Some("Yōichi Sai"), Some(100)).copy(originalTitle = Some("Quill"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(49258)))
  }

  it should "take its director's staging both titles bill under a banner, when it is the only record billing the work" in {
    // UK Flicks' "Royal Shakespeare Company: Macbeth" {Polly Findlay} [133′] ×9: TMDB's "RSC Live: Macbeth" (2018,
    // 123′) is reached only by her filmography, the one-word work names it, and the listing publishes no year.
    val films = Seq(F(512470, "RSC Live: Macbeth", 2018, "Polly Findlay", 123, 2, searched = false),
      F(27883, "Macbeth", 1948, "Orson Welles", 107, 20), F(225728, "Macbeth", 2015, "Justin Kurzel", 113, 30))
    val l = listing(Multikino, "Royal Shakespeare Company: Macbeth", None, Some("Polly Findlay"), Some(133))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(512470)))
  }

  "A listing whose own whole-title search returns one film" should "take it though the title's shorter form names others, when the film carries every word" in {
    // ES Ocine's "Manon (BALLET LIVE)" [165′] ×7, published as "Manon": its whole-title search returns only TMDB's
    // "BALLET LIVE. MANON. ROYAL ÓPERA HOUSE", denied at 2.4% by the cut alone (the original title reads as a
    // fragment of it); "Manon" names twenty films, none of them a ballet.
    val films = Seq(F(471328, "BALLET LIVE. MANON. ROYAL ÓPERA HOUSE", 2018, "", 0, 0.3),
      F(132332, "Manon", 1949, "Henri-Georges Clouzot", 101, 8), F(1071117, "Manon", 2001, "Someone", 163, 2))
    val l = listing(Multikino, "Manon (BALLET LIVE)", None, None, Some(165)).copy(originalTitle = Some("Manon"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(471328)))
  }

  it should "not take a one-word work's film when no year says which" in {
    val films = Seq(F(1651192, "Leonas, el instinto más salvaje", 2026, "Juan Manuel Cotelo", 94, 2))
    val l = listing(Multikino, "Leonas", None, Some("Juan Manuel Cotelo"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe None)
  }

  "A listing that publishes a film's title without its colon subtitle" should "take that film when TMDB ranks it first and no other fits" in {
    // US, 1,915 listings of "BTS WORLD TOUR 'ARIRANG' IN BUENOS AIRES" / "… IN SÃO PAULO": TMDB's first
    // hit is "BTS World Tour 'Arirang' in Buenos Aires: Live Viewing", measured as a fragment of it; the
    // director walk's 2022 Seoul concert film was the best candidate left. Neither pipeline matched them.
    val films = Seq(F(1770237, "BTS World Tour 'Arirang' in Buenos Aires: Live Viewing", 2026, "", 0, 5),
      F(939984, "BTS: Permission to Dance on Stage - Seoul", 2022, "Jungjae HA", 195, 20))
    val ls = Seq(Multikino, Helios).map(listing(_, "BTS WORLD TOUR 'ARIRANG' IN BUENOS AIRES", director = Some("Jungjae HA"), runtime = Some(195)))
    val r = shipped(ls, films)
    allTake(r, ls, 1770237)
  }

  it should "take it though its runtime is a quarter hour off, the listing billing the work under a shorter subtitle" in {
    // DE ×140 "BTS World Tour 'ARIRANG' In Buenos Aires: Live" (195 min): TMDB's German record of
    // "…: Live Viewing" states 180. The title only measured a fragment of it, and that title's weight
    // with the runtime gap vetoed the one record the title names, as if it were another film.
    val films = Seq(F(1770237, "BTS World Tour 'Arirang'  in Buenos Aires: Live Viewing", 2026, "", 180, 5),
      F(1701849, "BTS WORLD TOUR [ARIRANG] in Busan", 2026, "Ha Jung-jae", 180, 5))
    val ls = Seq(Multikino, Helios).map(listing(_, "BTS World Tour 'ARIRANG' In Buenos Aires: Live", Some(2026), Some("Jungjae Ha"), Some(195)))
    val r = shipped(ls, films)
    allTake(r, ls, 1770237)
  }

  "Listings carrying one chain's catalogue id" should "be one film, whatever each venue calls it" in {
    // US Showcase lists ONE "It" (boxoffice 144685) at every venue, a bare listing beside its credited
    // siblings; a chain's id is global to it (0 ids reused for another film across the five recorded
    // corpora). Here one venue bills the film under a title no search reaches.
    val films = Seq(F(1417, "Pan's Labyrinth", 2006, "Guillermo del Toro", 119), F(399055, "The Shape of Water", 2017, "Guillermo del Toro", 123))
    val showcase = Seq(CatalogueId("boxoffice", "1000045847"))
    val credited = listing(Multikino, "Pan's Labyrinth", director = Some("Guillermo del Toro"), runtime = Some(119)).copy(catalogueIds = showcase)
    val spanish  = listing(Helios, "El laberinto del fauno").copy(catalogueIds = showcase)
    val r = shipped(Seq(credited, spanish), films)
    withClue(rendered(r, Seq(credited, spanish))) {
      r.decisionOf(spanish.key).film shouldBe Some(TmdbId(1417))
    }
    // Another id is another film of that chain: the title alone reaches nothing.
    val other = spanish.copy(catalogueIds = Seq(CatalogueId("boxoffice", "1000045848")))
    thePoint {
      shipped(Seq(credited, other), films).decisionOf(other.key).film shouldBe None
    }
  }

  "Listings carrying one box office's own event id" should "join no other venue's: each Spektrix client numbers its own events" in {
    // UK recording 38326582997: BEAM Hertford's Spektrix event 255201AKJCQBKLRQQMCGTVCMMBCTCSBJK is its "Flashback
    // Noirvember: Mildred Pierce" (1945, Curtiz); Picture House Uckfield's client numbers its "Heart of the Beast" the same.
    // Read as one chain's id, it joined the two and served Curtiz's slot under Ayer's 2026 film — five BEAM classics so,
    // and 52 of the 56 Spektrix ids two UK venues shared named two films.
    val films = Seq(F(3309, "Mildred Pierce", 1945, "Michael Curtiz", 111), F(1263337, "Heart of the Beast", 2026, "David Ayer", 101))
    def own(cinema: Cinema, title: String, year: Option[Int], director: String, runtime: Int) =
      Listing.of(cinema, models.CinemaMovie(models.Movie(title, runtimeMinutes = Some(runtime), releaseYear = year), cinema, None, None, None,
        Nil, Seq(director), Nil, externalIds = Map("spektrix" -> "255201AKJCQBKLRQQMCGTVCMMBCTCSBJK")), normalizer)
    val classic = own(Multikino, "Flashback Noirvember: Mildred Pierce", Some(1945), "Michael Curtiz", 111)
    val current = own(Helios, "Heart of the Beast", None, "David Ayer", 101)
    val r = shipped(Seq(classic, current), films)
    withClue(Seq(classic, current).map(l => r.decisionOf(l.key).render).mkString("\n")) {
      r.decisionOf(classic.key).film shouldBe Some(TmdbId(3309))
      r.decisionOf(current.key).film shouldBe Some(TmdbId(1263337))
    }
    classic.catalogueIds should not equal current.catalogueIds
  }

  "Listings a feed links to one catalogue entry" should "be one film only where their titles agree: an aggregator can mislink" in {
    // A Webedia id is the feed's link of a screening to its entry, not the venue's naming of its film: Filmstarts files
    // seven venues' different programmes under one placeholder (51988, "Film Program"). Unlike a chain's own id, it never
    // carries a title no search reaches onto the film another venue's credits name.
    val films = Seq(F(1417, "Pan's Labyrinth", 2006, "Guillermo del Toro", 119), F(399055, "The Shape of Water", 2017, "Guillermo del Toro", 123))
    val fed      = Seq(CatalogueId("webedia", "10442"))
    val credited = listing(Multikino, "Pan's Labyrinth", director = Some("Guillermo del Toro"), runtime = Some(119)).copy(catalogueIds = fed)
    val spanish  = listing(Helios, "El laberinto del fauno").copy(catalogueIds = fed)
    val r = shipped(Seq(credited, spanish), films)
    withClue(rendered(r, Seq(credited, spanish))) {
      r.decisionOf(spanish.key).film shouldBe None
      r.decisionOf(credited.key).film shouldBe Some(TmdbId(1417))
    }
  }

  it should "keep a re-release's bare listings on the film their credited siblings name, not a namesake of the re-release year" in {
    // US Showcase "9 to 5 (2026)" (boxoffice 1000052877): two venues credit Colin Higgins, two publish
    // only the title, whose "(2026)" dated them onto a two-minute 2026 short about a dachshund.
    val films = Seq(F(19494, "Nine to Five", 1980, "Colin Higgins", 110, 12.0, alternatives = Seq("9 to 5")),
      F(1683690, "9 to 5", 2026, "Castiel Collyer", 2, 0.2))
    val showcase = Seq(CatalogueId("boxoffice", "1000052877"))
    val credited = Seq(Multikino, Helios).map(v => listing(v, "9 to 5 (2026)", Some(2026), Some("Colin Higgins"), Some(110)).copy(catalogueIds = showcase))
    val bare     = Seq(KinoApollo, Rialto).map(v => listing(v, "9 to 5 (2026)", Some(2026)).copy(catalogueIds = showcase))
    val r = shipped(credited ++ bare, films)
    withClue(rendered(r, (credited ++ bare))) {
      (credited ++ bare).map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(19494)))
    }
    r.violations shouldBe 0
  }

  "A season listing's banner" should "name its house from every season production of its work, not only those its own search found" in {
    // The Met's record reached the family through another venue's search only; as evidence it names
    // the banner's house by its words (`MetSeasonHouseCase`).
    import MetSeasonHouseCase.*
    val r = IdentityResolver.resolve(Seq(cosi, carmen, other), lookups(normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, Seq(cosi, carmen, other))) {
      r.decisionOf(carmen.key).film should not be Some(RboCarmen)
      r.decisionOf(cosi.key).film should not be Some(RboCosi)
    }
  }

  it should "take its house's record of the work dated in its season, when TMDB's title of it names no season" in {
    // US Flicks' "Met Opera 2026-27: Così fan tutte" {The Metropolitan Opera} ×356 (recording 37216285654): TMDB's
    // US title of the Met's 2026 Così is "The Metropolitan Opera: Così fan tutte" (1703620, twelfth in the search),
    // naming no season, so no season production was found; Royal Ballet & Opera's 2026/27 Così ranks first and is
    // another house's. The banner is the Met's by the season records of its other works.
    val films = Seq(F(1703620, "The Metropolitan Opera: Così fan tutte", 2026, "Phelim McDermott", 0, 1),
      F(1702775, "Royal Ballet & Opera 2026/27: Così fan tutte", 2027, "", 0, 20),
      F(455831, "The Metropolitan Opera: Così fan tutte", 2018, "Phelim McDermott", 200, 3),
      F(551689, "Così fan tutte", 1989, "Peter Sellars", 240, 8),
      F(1703629, "The Metropolitan Opera 2026/27: La Fanciulla del West", 2027, "", 0, 2),
      F(1703622, "The Metropolitan Opera 2026/27: Macbeth", 2026, "", 0, 2))
    val cosi   = listing(Multikino, "Met Opera 2026-27: Così fan tutte", None, Some("The Metropolitan Opera"))
    val others = Seq(listing(Multikino, "Met Opera 2026-27: La Fanciulla del West"), listing(Multikino, "Met Opera 2026-27: Macbeth"))
    val r = shipped(cosi +: others, films)
    withClue(rendered(r, (cosi +: others))) {
      r.decisionOf(cosi.key).film shouldBe Some(TmdbId(1703620))
      others.map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(1703629)), Some(TmdbId(1703622)))
    }
  }

  it should "take its house's record of the work from the season its title dates, whatever running time TMDB files" in {
    // US Flicks' "MetOpera: Carmen (2009)" [240′] ×514 (recording 573, screening 21 October 2026): the Met's 2009/10 Live in
    // HD Carmen, TMDB's "Bizet: Carmen" (aired 15 January 2010, 166′), filed under the Met's name only as an alternative.
    // "MetOpera" read as no house, so the record was a screen namesake, and the learned runtime-gap veto denied it besides:
    // a relay's running time is its screening's, intervals and all. The Met's later records of the work, and the Opéra
    // Comique's 2009 one, are other productions.
    val us = unitedStatesCinema
    val films = metCarmenRecords("Gary Halvorson") ++ Seq(
      F(980603, "CARMEN (2009) Opéra Comique", 2009, "", 0, 1),
      F(21193, "Carmen", 1984, "Francesco Rosi", 152, 8))
    def met(raw: String, year: Option[Int], director: Option[String], runtime: Int) =
      listing(us, raw, year, director, Some(runtime)).copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 10, 21))))
    // beside a title-linked sibling of another season (Lark Theater's, crediting the composer), which denies the 2010 record
    // and is no withdrawal of it: one house stages a work once a season, so the sibling's denial says it is another
    // production, never that this one is
    val carmen = met("MetOpera: Carmen (2009)", None, None, 240)
    val later  = met("MetOpera: Carmen (2023-24)", Some(2024), Some("Georges Bizet"), 212)
    val r = shipped(Seq(carmen, later), films)
    withClue(Seq(carmen, later).map(l => r.decisionOf(l.key).render).mkString("\n")) {
      r.decisionOf(carmen.key).film shouldBe Some(TmdbId(248042))
      r.decisionOf(later.key).film should not be Some(248042)
    }
  }

  it should "date an encore by the performance its synopsis names, not by the encore's year" in {
    // US Showcase's "The Metropolitan Opera: Carmen (2026 ENCORE)" {Richard Eyre} [182′] ×17, prod 2026-10-21 (recording
    // 573): an encore of "the indelible 2010 Met performance", its synopsis says — TMDB's "Bizet: Carmen" (aired 15 January
    // 2010). Its year dates the encore, so the billing dated no season, and it took the Met's 2019 revival of the staging,
    // which credits the same stage director.
    val us = unitedStatesCinema
    val films = metCarmenRecords("Richard Eyre")
    val synopsis = "Richard Eyre’s beloved production of Bizet’s masterpiece returns to theaters, led by mezzo-soprano Elīna " +
      "Garanča as the title character and tenor Roberto Alagna as Don José in the indelible 2010 Met performance—a fan " +
      "favorite of The Met: Live in HD series. Yannick Nézet-Séguin conducts in his company-debut season."
    val encore = Listing.of(us, models.CinemaMovie(models.Movie("The Metropolitan Opera: Carmen (2026 ENCORE)", runtimeMinutes = Some(182)),
      us, None, Some("https://www.showcasecinemas.com/movies/1000048089"), Some(synopsis), Nil, Seq("Richard Eyre"),
      Seq(models.Showtime(java.time.LocalDate.of(2026, 11, 14).atTime(18, 0), None))), normalizer)
    encore.performanceYear shouldBe Some(2010)
    val r = shipped(Seq(encore), films)
    thePoint {
      withClue(r.decisionOf(encore.key).render)(r.decisionOf(encore.key).film shouldBe Some(TmdbId(248042)))
    }
  }

  it should "take the season's record of its work aired the day it screens, under a banner naming its art alone" in {
    // ES Ocine's "Carmen (OPERA LIVE)" [185′] ×7 (recording 38713274617) screens on 10 November 2026, the day the Royal
    // Ballet & Opera's 2026/27 Carmen airs live (1702759; DE premiumkino bills it "carmen-bizet-royal-ballet-und-opera-
    // 2026-27-live/20261110"). "Carmen 2026" finds it, but "Carmen" named Bizet's opera and two Carmen ballets, so the
    // season record named no one work, and the learned cannot-link cut denied it besides. "OPERA" names the opera.
    val es = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.country == models.Country.Spain)).get
    val films = Seq(
      F(1702759, "Royal Ballet & Opera 2026/27: Carmen", 2026, "", 0, 1, released = Some(java.time.LocalDate.of(2026, 11, 10))),
      F(1740965, "Carmen: Salzburger Festspiele 2026", 2026, "Gabriela Carrizo", 0, 2, released = Some(java.time.LocalDate.of(2026, 8, 8))),
      F(1593191, "Carmen", 2025, "", 0, 2),
      F(21193, "Carmen", 1984, "Francesco Rosi", 152, 8))
    val carmen = listing(es, "Carmen (OPERA LIVE)", runtime = Some(185))
      .copy(originalTitle = Some("Carmen"), screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 11, 10))))
    val r = shipped(Seq(carmen), films)
    withClue(r.decisionOf(carmen.key).render) {
      r.decisionOf(carmen.key).film shouldBe Some(TmdbId(1702759))
    }
  }

  it should "not take a sequel whose title runs on from a film the listing names exactly" in {
    val films = Seq(F(346364, "It", 2017, "Andy Muschietti", 135, 60), F(474350, "It: Chapter Two", 2019, "Andy Muschietti", 169, 50))
    val l = listing(Multikino, "It")
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film should not be Some(474350))
  }

  "A decorated spelling" should "take the film its plain siblings' own evidence matched" in {
    val films = Seq(F(1, "Lalka", 2026, "Maciej Kawalski", 150, 5), F(2, "Lalka", 1968, "Wojciech Has", 159, 8))
    val plain = Seq(Multikino, Helios, KinoApollo).map(listing(_, "Lalka", Some(2026), Some("Maciej Kawalski")))
    val decorated = listing(KinoMuza, "Oficjalna premiera: Lalka")
    val r = resolve(plain :+ decorated, films)
    r.decisionOf(plain.head.key).film shouldBe Some(TmdbId(1))
    r.decisionOf(decorated.key).film shouldBe Some(TmdbId(1))
    together(r, plain.head, decorated) shouldBe true
  }

  "A listing whose own title search is empty" should
    "be offered the film its identical title's siblings reached, and take it on its own facts" in {
    // PL, "Vincent. Legenda oceanu": TMDB titles the film "The Last Whale Singer", so the Polish
    // title's own search is empty; the credited venues reach it through their director. One venue
    // publishes a year and a credit the record contradicts, so its own evidence denies the film
    // and it is kept apart from them. A venue publishing the film's year and running time but no
    // credit is title-linked to both — ambiguous, so it stays alone (A2) — and, with no candidate
    // of its own, was NoCandidate. Its identical title's siblings' candidates are its candidates
    // too, scored on its own facts.
    val films    = Seq(lastWhaleSinger)
    val credited = Seq(Multikino, Helios, Rialto).map(listing(_, "Vincent. Legenda oceanu", Some(2025), Some("Reza Memari")))
    val denier   = listing(KinoMuza, "Vincent. Legenda oceanu", Some(1998), Some("Pavel Hrubos"))
    val dated    = listing(KinoApollo, "VINCENT. LEGENDA OCEANU", Some(2025), runtime = Some(91))
    val r = resolve(credited ++ Seq(denier, dated), films)
    withClue(rendered(r, (credited ++ Seq(denier, dated)))) {
      r.decisionOf(credited.head.key).film shouldBe Some(TmdbId(677558))
      r.decisionOf(denier.key).film shouldBe None
      r.decisionOf(dated.key).film shouldBe Some(TmdbId(677558))
    }
    r.violations shouldBe 0
  }

  "A spelling a learned venue decoration wraps" should "take the film its plain siblings matched" in {
    // A strand no title rule strips (Cineworld's "(4DX Rewind) Shrek" was one until its rule):
    // the whole title names no film, so its own search is
    // empty and the plain "Shrek" the other venues list never reaches it. "(Retro Rewind)" is a
    // LEARNED decoration (it recurs around other films' titles and no record carries it), so
    // "Shrek" is one of its title shapes: searched and read by the title relation, and the film
    // it then takes on its own joins it to its plain siblings.
    val films     = Seq(F(808, "Shrek", 2001, "Andrew Adamson", 90, 60), F(809, "Shrek 2", 2004, "Andrew Adamson", 93, 50))
    val plain     = Seq(Multikino, Helios).map(listing(_, "Shrek", Some(2001), Some("Andrew Adamson")))
    val decorated = Seq(KinoApollo, KinoMuza).map(listing(_, "(Retro Rewind) Shrek"))
    val learned   = TitleDecorations(Set(Seq("retro", "rewind")), Set.empty)
    def run(d: TitleDecorations) = IdentityResolver.resolve(plain ++ decorated, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = weights, decorations = d))
    val r = run(learned)
    withClue(rendered(r, (plain ++ decorated))) {
      (plain ++ decorated).map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(4)(Some(TmdbId(808)))
      together(r, plain.head, decorated.head) shouldBe true
    }
    r.violations shouldBe 0
    // Without the learned decoration the spelling names nothing, as before.
    decorated.map(l => run(TitleDecorations.None).decisionOf(l.key).film) shouldBe Seq(None, None)
  }

  it should "be corroborated by the venues listing the title it wraps, as a bare listing of that title is" in {
    // PL, Ekobilet's "Mistyczka 2D PL": nothing but the title. Undecorated it is a bare
    // "Mistyczka", which the other venues list with the film's year and director; they corroborate
    // it as they corroborate each other's bare listings. It is not title-linked to them (a learned
    // decoration relates it to a FILM, never to a listing), so without their corroboration it
    // stays below the cut.
    val films     = Seq(F(1731866, "Mistyczka", 2026, "Jan Sobierajski", 100, 1), F(2, "Mistyczka", 1994, "Someone Else", 90, 2))
    val plain     = Seq(Multikino, Helios, Rialto).map(listing(_, "Mistyczka", Some(2026), Some("Jan Sobierajski")))
    val decorated = listing(KinoApollo, "Mistyczka 2D PL")
    val learned   = TitleDecorations(Set.empty, Set(Seq("2d", "pl")))
    val r = IdentityResolver.resolve(plain :+ decorated, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(decorations = learned))
    withClue(rendered(r, (plain :+ decorated))) {
      r.decisionOf(plain.head.key).film shouldBe Some(TmdbId(1731866))
      r.decisionOf(decorated.key).film shouldBe Some(TmdbId(1731866))
    }
    r.violations shouldBe 0
  }

  it should "not be title-linked by it to another venue's bare namesake" in {
    // UK, Cineworld's "Horror Season 2026 Dracula" crediting Terence Fisher: stripped of its learned
    // season banner it is searched as "Dracula", but it is not a segment sibling of every venue's
    // bare "Dracula". A must-link to one listing Besson's film, whose facts deny Fisher's, would
    // withdraw its own match (a title-linked sibling denies it) and leave it unmatched.
    val films   = Seq(F(11868, "Dracula", 1958, "Terence Fisher", 82, 8), F(1246049, "Dracula", 2025, "Luc Besson", 130, 60))
    val season  = Seq(Multikino, Helios).map(listing(_, "Horror Season 2026 Dracula", director = Some("Terence Fisher"), runtime = Some(82)))
    val besson  = listing(KinoApollo, "Dracula", Some(2025), Some("Luc Besson"), Some(130))
    val learned = TitleDecorations(Set(Seq("horror", "season", "2026")), Set.empty)
    val r = IdentityResolver.resolve(season :+ besson, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = weights, decorations = learned))
    withClue(rendered(r, (season :+ besson))) {
      season.map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(11868)), Some(TmdbId(11868)))
      r.decisionOf(besson.key).film shouldBe Some(TmdbId(1246049))
      r.edges.exists(e => e.must && e.reason == "title-segment") shouldBe false
    }
    r.violations shouldBe 0
  }

  it should "not be drawn from a year range's last year to a listing titled only by that year" in {
    // DE, recording 3571: Bambi's " (1989)" is kinoheld's entry for Teito Taisen, its German title blank. Mal seh'n
    // Kino's "B-MOVIE – LUST & SOUND IN WESTBERLIN 1979 – 1989", split at the range's dash, had a piece "1989", and
    // the title-segment must-link served the bare year — Takashige Ichise's 1989 film — as B-Movie (2015).
    val films  = Seq(F(318042, "B-Movie: Lust & Sound in West-Berlin 1979-1989", 2015, "Jörg A. Hoppe", 92, 2))
    val ranged = listing(KinoApollo, "B-MOVIE – LUST & SOUND IN WESTBERLIN 1979 – 1989")
    val bare   = listing(Multikino, " (1989)", director = Some("Takashige Ichise"))
    val r = resolve(Seq(ranged, bare), films)
    withClue(rendered(r, Seq(ranged, bare))) {
      r.edges.exists(e => e.must && e.reason == "title-segment") shouldBe false
      r.decisionOf(bare.key).film should not be Some(318042)
    }
  }

  it should "keep the directors its peeled banner names as what narrows its namesakes" in {
    // DE Babylon (Mitte)'s "Hitchcock & Chabrol: Spellbound", nothing else published: "Hitchcock & Chabrol" is a learned
    // banner (the cinema's series, recording 38666576506), and peeled it left a bare "Spellbound" that pooled to the most
    // popular record of the title, the 2024 animation (measure run 38703015688). The banner still names whose film it
    // shows: of the films the title names, Hitchcock's 1945 one — never a namesake none of its names directed.
    val films   = Seq(F(592983, "Spellbound", 2024, "Vicky Jenson", 109, 60), F(4174, "Spellbound", 1945, "Alfred Hitchcock", 111, 15),
      F(92499, "Spellbound", 2011, "Hwang In-ho", 100, 8))
    val l       = listing(KinoApollo, "Hitchcock & Chabrol: Spellbound")
    val learned = TitleDecorations(Set(Seq("hitchcock", "chabrol")), Set.empty)
    val d = IdentityResolver.resolve(Seq(l), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(decorations = learned)).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(4174)))
  }

  it should "walk to the films of a director it names whole after the title, and read him as its credit" in {
    // DE Caligari FilmBühne Wiesbaden's "ES (ULRICH SCHAMONI)", nothing else published (recording 38713274617): pooled
    // with the corpus's bare and credited "Es" billings, it took Muschietti's 2017 "It", TMDB's German "Es" (judged
    // wrong 10-13). Its closing credit names Ulrich Schamoni, who directed the 1966 "Es" — the film it shows, which
    // TMDB's search of "Es" does not reach: only his films do ([[CandidateQuery.TitleCredit]]).
    val films    = Seq(F(346364, "Es", 2017, "Andy Muschietti", 135, 21, original = Some("It")),
      F(133035, "Es", 1966, "Ulrich Schamoni", 86, 0.8, searched = false))
    val credited = listing(KinoApollo, "ES (ULRICH SCHAMONI)")
    val bare     = Seq(Multikino, Helios).map(listing(_, "Es"))
    val dated    = listing(KinoMuza, "ES", Some(2017), Some("Andy Muschietti"))
    val r = resolve(credited +: bare :+ dated, films)
    withClue(rendered(r, (credited +: bare :+ dated))) {
      r.decisionOf(credited.key).film shouldBe Some(TmdbId(133035))
      r.decisionOf(dated.key).film shouldBe Some(TmdbId(346364))
    }
    // a name heading the title is its subject as often as its maker: a closing credit only when it names the director WHOLE
    resolve(Seq(listing(KinoApollo, "ES (SCHAMONI)")), films).decisionOf(listing(KinoApollo, "ES (SCHAMONI)").key).film should not be Some(133035)
  }

  it should "deny a film of another part than the one its title numbers and subtitles" in {
    // DE Union Filmtheater Friedrichshagen's "DAS INDISCHE GRABMAL (TEIL 1, DIE SENDUNG DES YOGHI)" (recording 38713274617)
    // took Lang's 1959 "Das indische Grabmal" by its bare top hit (judged wrong: Joe May's 1921 first part).
    val films = Seq(F(70555, "Das indische Grabmal", 1959, "Fritz Lang", 101, 3))
    val part  = listing(KinoApollo, "DAS INDISCHE GRABMAL (TEIL 1, DIE SENDUNG DES YOGHI)")
    resolve(Seq(part), films).decisionOf(part.key).film should not be Some(70555)
  }

  it should "not take a film by another director than the one its title credits, whatever year a feed copied onto it" in {
    // DE ScharfrichterKino's "Alpha (dir. Ducournau)" (recording 38713274617) carried kinoheld's copied year and credit of
    // Shiv Rawail's 2026 "Alpha", and took it (judged wrong: Julia Ducournau's Alpha). Intake now reads the venue's own
    // credit into the listing's director (services.titles.TitleFacts), over the copied one: an ordinary credit, which a
    // film by another director does not answer.
    val films  = Seq(F(1122030, "Alpha", 2026, "Shiv Rawail", 160, 8), F(1284460, "Alpha", 2025, "Julia Ducournau", 128, 6))
    val marked = listing(KinoApollo, "Alpha", Some(2026), Some("Ducournau"))
    resolve(Seq(marked), films).decisionOf(marked.key).film should not be Some(1122030)
  }

  it should "read the credit its billing carries into the listing, from the billing a client already cleaned" in {
    // the identity model reads the row as scraped: a client that cleans its titles itself (`cinemaClean`) keeps the
    // billing in `rawTitle`, and the model reads the venue's credit off it, over the feed's copied one
    val germany = services.titles.TitleNormalizer.forCountry(models.Country.Germany)
    val raw     = "Alpha (dir. Ducournau)"
    val row = models.CinemaMovie(models.Movie(germany.cinemaClean(TitleRuleKey("kinoheld"), raw), rawTitle = Some(raw), releaseYear = Some(2026)),
      KinoApollo, None, None, None, Nil, Seq("Shiv Rawail"), Nil)
    val read = Listing.of(KinoApollo, row, germany)
    (read.title, read.directors) shouldBe ("Alpha", Seq("Ducournau"))
  }

  "A listing that publishes only a title" should
    "not be denied its credited siblings' film by the title relation alone" in {
    // PL, the Polish title of a foreign film: TMDB's record carries only the original title, so a
    // bare listing's title shares no word with it (`title=none`). The credited siblings reach it
    // through their director; the bare same-titled one and the bannered one must follow them —
    // nothing they publish contradicts the film, and a title relation is a score, not a veto.
    val films     = Seq(lastWhaleSinger)
    val credited  = vincentCredited
    val bare      = listing(KinoApollo, "VINCENT. LEGENDA OCEANU")
    val bannered  = listing(KinoMuza, "Dyskusyjny Klub Bajkowy: Vincent. Legenda oceanu")
    val r = resolve(credited ++ Seq(bare, bannered), films)
    val shown = (credited ++ Seq(bare, bannered)).map(l => r.decisionOf(l.key).render).distinct.mkString("\n")
    withClue(shown) {
      (credited ++ Seq(bare, bannered)).map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(4)(Some(TmdbId(677558)))
      together(r, credited.head, bare) shouldBe true
      together(r, credited.head, bannered) shouldBe true
    }
    r.violations shouldBe 0
  }

  it should "still be denied a film one published fact contradicts" in {
    // The same shape, but the bare listing states a year decades from the film's: a fact, so the
    // veto stands and the listing stays off the credited cluster.
    val films    = Seq(lastWhaleSinger)
    val credited = vincentCredited
    val dated    = listing(KinoApollo, "VINCENT. LEGENDA OCEANU", Some(1975))
    val r = resolve(credited :+ dated, films)
    r.decisionOf(credited.head.key).film shouldBe Some(TmdbId(677558))
    r.decisionOf(dated.key).film shouldBe None
    together(r, credited.head, dated) shouldBe false
    r.violations shouldBe 0
  }

  /** The fixture calibration with a listing-listing cannot-link cut strict enough that two
   *  listings whose titles only overlap fall below it, as the production cut does. */
  private val strictPairCut = weights.copy(scopes = weights.scopes.updatedWith(IdentityMeasures.ListingListing)(_.map(s =>
    s.copy(thresholds = s.thresholds.updated("cannotLink", IdentityCalibration.Threshold(0.5))))))

  "A bare listing beside its credited decorated siblings" should
    "take their film when the two publish no fact to compare" in {
    // PL, ADA Kino Studyjne's bare "Tony": every other venue lists it under a programme banner
    // with an access-format suffix. The pair's titles only overlap one way round, but nothing the
    // bare one publishes can contradict its siblings, so the pair's score is no veto and the
    // title-segment must-link joins them. (The bare listing's venue sorts first, so the pair is
    // measured from its side: the order the veto used to depend on.)
    val films     = tonyFilms
    val decorated = tonyDecorated
    val bare      = listing(Helios, "Tony")
    val r = IdentityResolver.resolve(decorated :+ bare, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = strictPairCut))
    withClue(rendered(r, (decorated :+ bare))) {
      r.decisionOf(decorated.head.key).film shouldBe Some(TmdbId(1329016))
      r.decisionOf(bare.key).film shouldBe Some(TmdbId(1329016))
      together(r, decorated.head, bare) shouldBe true
    }
    r.violations shouldBe 0
  }

  it should "stay apart from them when a year it publishes contradicts theirs" in {
    val films     = tonyFilms
    val decorated = tonyDecorated
    val dated     = listing(Helios, "Tony", Some(2003))
    val r = IdentityResolver.resolve(decorated :+ dated, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = strictPairCut))
    r.decisionOf(decorated.head.key).film shouldBe Some(TmdbId(1329016))
    together(r, decorated.head, dated) shouldBe false
    r.decisionOf(dated.key).film should not be Some(1329016)
    r.violations shouldBe 0
  }

  "Two listings no film database answers for" should
    "stay apart when the years and directors they publish contradict, with no film to tell them apart" in {
    // DE production shadow, lookups still sparse: Sheri Hagen's "Billie" (2025) and James Erskine's
    // "Billie – Legende des Jazz" (2020). The shorter title is a whole segment of the longer, which
    // must-links them; their own facts are what keep them apart, film or no film.
    val hagen   = Seq(Multikino, Helios).map(listing(_, "Billie", Some(2025), Some("Sheri Hagen"), Some(101)))
    val erskine = Seq(KinoMuza, Rialto).map(listing(_, "Billie – Legende des Jazz", Some(2020), Some("James Erskine"), Some(98)))
    Seq(weights, strictPairCut).foreach { cut =>
      val r = IdentityResolver.resolve(hagen ++ erskine, new FilmTable(Nil, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = cut))
      together(r, hagen.head, hagen(1)) shouldBe true
      together(r, erskine.head, erskine(1)) shouldBe true
      together(r, hagen.head, erskine.head) shouldBe false
      r.violations shouldBe 0
    }
  }

  it should "join a decorated spelling to its plain sibling when neither publishes a fact to compare" in {
    val plain     = listing(Helios, "Lalka")
    val decorated = listing(KinoMuza, "Astra Seniora - Lalka")
    Seq(weights, strictPairCut).foreach { cut =>
      val r = IdentityResolver.resolve(Seq(plain, decorated), new FilmTable(Nil, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = cut))
      together(r, plain, decorated) shouldBe true
      r.violations shouldBe 0
    }
  }

  it should "not join a title that is only a year to a billing whose year range a spaced dash splits" in {
    // DE recording 3650 (Verify scrape recording #2493): kinoheld titles Bambi's "帝都大戦" (1989) only "(1989)", and Mal
    // seh'n Kino bills "B-MOVIE – LUST & SOUND IN WESTBERLIN 1979 – 1989", whose spaced dash leaves "1989" a piece. The
    // year's key was the piece's, so the title-segment must-link served the Japanese film under B-Movie (2015).
    val year     = listing(Helios, "(1989)", director = Some("Takashige Ichise"))
    val bMovie   = listing(KinoMuza, "B-MOVIE – LUST & SOUND IN WESTBERLIN 1979 – 1989")
    Seq(weights, strictPairCut).foreach { cut =>
      val r = IdentityResolver.resolve(Seq(year, bMovie), new FilmTable(Nil, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = cut))
      together(r, year, bMovie) shouldBe false
    }
  }

  "A bare listing its own evidence cannot separate between two films" should
    "follow its title's credited siblings, not the database's popularity ranking" in {
    // Four 2026 films TMDB titles "Lalka"; the one the venue credits ranks LAST in the search, so
    // on ranking priors alone a bare listing scores it below the cannot-link cut — which is
    // ambiguity, not evidence of another film, and must not veto it.
    val films = Seq(F(1, "Lalka", 2026, "Maciej Kawalski", 150, 5), F(2, "Lalka", 2026, "Someone Else", 95, 80),
      F(3, "Lalka", 2026, "A Third", 100, 60), F(4, "Lalka", 2026, "A Fourth", 90, 40))
    val credited = Seq(Multikino).map(listing(_, "Lalka", Some(2026), Some("Maciej Kawalski")))
    val bare     = Seq(KinoApollo, KinoMuza, Rialto).map(listing(_, "Lalka"))
    val r = resolve(credited ++ bare, films)
    r.decisionOf(credited.head.key).film shouldBe Some(TmdbId(1))
    bare.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(3)(Some(TmdbId(1)))
    r.violations shouldBe 0
  }

  it should "not take a namesake its title names only as another country's title, beside a credited sibling of the film it names" in {
    // DE CinemaxX "Titans" ×3 (recording 573, Identity model convergence #2375): TMDB's search for "Titans" ranks "Remember
    // the Titans" (2000), whose Danish title it is, first and the 2026 Malayalam "Titans" ninth; CinemaxX Essen credits
    // that film's director. The bare listings took the 2000 film alone whenever no UNTAKEN sibling denied it, and went
    // back to the 2026 film once one came: the drift replay's seed-1 flip.
    val films    = Seq(F(10637, "Remember the Titans", 2000, "Boaz Yakin", 113, 14, alternatives = Seq("Titans")),
      F(869152, "Titans", 2026, "Prince Joy", 0, 1))
    val credited = listing(Multikino, "Titans", director = Some("Prince Joy"))
    val bare     = Seq(Helios, KinoApollo, Rialto).map(listing(_, "Titans"))
    val r = shipped(credited +: bare, films)
    r.decisionOf(credited.key).film shouldBe Some(TmdbId(869152))
    bare.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(869152))))
  }

  it should "keep the film its own feed links, beside a credited sibling of the namesake its title names" in {
    // DE Metro-Kino im Schloßhof's "Billie" [96′] (recording 573): Cineamo links it to the 2020 Billie Holiday documentary,
    // "Billie" only by its original title; Hansa Kino bills Sheri Hagen's 2026 "Billie" with her credit. Withdrawing the
    // linked take for the namesake (the Titans rule above, unguarded) moved it to Hagen's 108′ film.
    val films    = Seq(F(649137, "Billie - Legende des Jazz", 2020, "James Erskine", 96, 2, original = Some("Billie")),
      F(1544034, "Billie", 2026, "Sheri Hagen", 108, 1))
    val credited = listing(Multikino, "Billie", director = Some("Sheri Hagen"))
    val linked   = fed(listing(Helios, "Billie", runtime = Some(96)), "cineamo", "649137m")
    val r = shipped(Seq(credited, linked), films)
    r.decisionOf(credited.key).film shouldBe Some(TmdbId(1544034))
    withClue(r.decisionOf(linked.key).render)(r.decisionOf(linked.key).film shouldBe Some(TmdbId(649137)))
  }

  "A broadcast's bare listing" should "not take an old film its title-linked sibling's season denies" in {
    // The Met's 2026/27 "Samson et Dalila": one venue names the season, another lists the bare
    // title. TMDB's search for the Polish title returns only DeMille's 1949 film.
    val films  = samsonFilms
    val season = samsonSeason
    val bare   = samsonBare
    val r = resolve(season +: bare, films)
    (season +: bare).foreach(l => withClue(l.title + "\n" + (season +: bare).map(x => r.decisionOf(x.key).render).distinct.mkString("\n"))(r.decisionOf(l.key).film should not be Some(29993)))
    r.violations shouldBe 0
  }

  "A broadcast naming its season" should "take its season's production record, never a namesake film of another year" in {
    // The Met's 2026/27 "Silent Night": TMDB files the season's production as a film of its own,
    // crediting nobody, beside John Woo's 2023 action film — which ranks first and matches the
    // work's name exactly. A venue listing Woo's film keeps it.
    val films = Seq(F(891699, "Silent Night", 2023, "John Woo", 104, 60),
      F(1707867, "The Metropolitan Opera 2026/27: Silent Night", 2027, "", 0, 1))
    val met  = Seq(Multikino, Helios).map(listing(_, "Met Opera 2026-27: Silent Night")) :+
      listing(KinoMuza, "OPERA 2026/2027 - SILENT NIGHT - RETRANSMISJA")
    val woo  = listing(Rialto, "Silent Night", Some(2023), Some("John Woo"), Some(104))
    val r = resolve(met :+ woo, films)
    met.foreach(l => withClue(l.title + ": " + r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1707867))))
    r.decisionOf(woo.key).film shouldBe Some(TmdbId(891699))
    together(r, met.head, woo) shouldBe false
    r.violations shouldBe 0
  }

  it should "take its season's record when the venue names the work in its own language" in {
    // PL "Royal Ballet and Opera Sezon Kinowy 2026-27: Dziadek do orzechów": TMDB holds the season's record only as
    // "Royal Ballet & Opera 2026/27: The Nutcracker", which no search of the Polish title returns
    val films = Seq(F(1702790, "Royal Ballet & Opera 2026/27: The Nutcracker", 2026, "", 0, 3),
      F(495198, "Dziadek do orzechów", 1967, "Someone Else", 80, 8))
    val pl = Seq(Helios, KinoApollo).map(listing(_, "Royal Ballet and Opera Sezon Kinowy 2026-27: Dziadek do orzechów"))
    val r = resolve(pl, films)
    pl.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1702790))))
  }

  it should "take its house's season record of its work from its year, when the title names no season" in {
    // DE "Royal Ballet & Opera im Kino: Manon" [2026] {Kenneth MacMillan} ×59 and "MET Opera Live im Kino: Manon" [2027]
    // {Laurent Pelly} ×4: two houses' 2026/27 Manon, told apart by the year each venue publishes; neither title names
    // the season, and "Manon" alone ranks a dozen namesake films first
    val films = Seq(F(1702757, "Royal Ballet & Opera 2026/27: Manon", 2026, "", 0, 2), F(1703631, "The Metropolitan Opera 2026/27: Manon", 2027, "", 0, 2),
      F(132332, "Manon", 1949, "Henri-Georges Clouzot", 100, 9), F(370009, "Manon", 1986, "Someone", 135, 4))
    val rbo = Seq(Multikino, Helios).map(listing(_, "Royal Ballet & Opera im Kino: Manon", Some(2026), Some("Kenneth MacMillan"), Some(190)))
    val met = listing(KinoApollo, "MET Opera Live im Kino: Manon", Some(2027), Some("Laurent Pelly"), Some(264))
    val r = resolve(rbo :+ met, films)
    rbo.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1702757))))
    withClue(r.decisionOf(met.key).render)(r.decisionOf(met.key).film shouldBe Some(TmdbId(1703631)))
  }

  it should "take the one season record whose title is its own but for the season, and not choose between two seasons" in {
    // UK "Royal Ballet and Opera: Romeo and Juliet" {Kenneth MacMillan} [170′] ×127 screens May–June 2027: TMDB's
    // "Royal Ballet & Opera 2026/27: Romeo and Juliet", which the cut alone denied for its season marker
    val films = Seq(F(1702789, "Royal Ballet & Opera 2026/27: Romeo and Juliet", 2027, "", 0, 1),
      F(6003, "Romeo and Juliet", 1968, "Franco Zeffirelli", 138, 30))
    val ls = Seq(Multikino, Helios).map(listing(_, "Royal Ballet and Opera: Romeo and Juliet", None, Some("Kenneth MacMillan"), Some(170)))
    val r = resolve(ls, films)
    ls.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1702789))))
  }

  it should "stay apart from another season's broadcast of the same work, and not take its record" in {
    // The Royal Ballet's 2024/25 "The Nutcracker" has a record; its 2026/27 one does not yet. A
    // bare "The Nutcracker" is a segment of both seasons' titles.
    val films = Seq(F(1300037, "Royal Ballet & Opera 2024/25: The Nutcracker", 2024, "", 0, 3),
      F(149385, "The Nutcracker", 1985, "Carroll Ballard", 89, 20))
    val old  = listing(Multikino, "Royal Ballet & Opera 2024/25: The Nutcracker")
    val next = Seq(Helios, KinoApollo).map(listing(_, "RBO Cinema Season 2026-27: The Nutcracker"))
    val bare = listing(Rialto, "The Nutcracker")
    val r = resolve(Seq(old, bare) ++ next, films)
    r.decisionOf(old.key).film shouldBe Some(TmdbId(1300037))
    next.foreach { l =>
      withClue(r.decisionOf(l.key).render) { Seq(Some(1300037), Some(149385)) should not contain r.decisionOf(l.key).film }
      together(r, old, l) shouldBe false
    }
    r.violations shouldBe 0
  }

  it should "take neither of two houses' records of its work in its season when nothing it publishes tells them apart" in {
    val films = Seq(F(1, "The Metropolitan Opera 2026/27: Carmen", 2027, "", 0, 5),
      F(2, "Royal Ballet & Opera 2026/27: Carmen", 2027, "", 0, 3))
    val opera = listing(Multikino, "OPERA 2026/2027 - CARMEN")
    val r = resolve(Seq(opera), films)
    withClue(r.decisionOf(opera.key).render)(r.decisionOf(opera.key).film shouldBe None)
  }

  it should "not take another house's record of its work, when its banner's other works name its own house" in {
    // UK venues list the Royal Ballet & Opera season as "RBO Cinema Season 2026-27: …"; TMDB files
    // RBO's Swan Lake and Alice, but its Manon only under the Met. Which house a banner is, is what
    // its other works' records say — never a list of houses.
    val films = seasonRecords
    def rbo(work: String) = Seq(Helios, KinoApollo).map(listing(_, s"RBO Cinema Season 2026-27: $work"))
    def met(work: String) = Seq(Multikino, Rialto).map(listing(_, s"Met Opera 2026-27: $work"))
    val (swan, alice, rboManon) = (rbo("Swan Lake"), rbo("Alice's Adventures in Wonderland"), rbo("Manon"))
    val (metManon, metMacbeth)  = (met("Manon"), met("Macbeth"))
    val r = resolve(swan ++ alice ++ rboManon ++ metManon ++ metMacbeth, films)
    swan.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1702782)))
    alice.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1702778)))
    metManon.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1703631)))
    rboManon.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(1703631)))
    together(r, rboManon.head, metManon.head) shouldBe false
    r.violations shouldBe 0
  }

  it should "keep its own house's season record beside a title-linked sibling denying it as another house's" in {
    // UK, run 38355584482: Savoy's "The Metropolitan Opera: Macbeth" ×6, Old Market Hall's "…: MACBETH", Wetherby's — each
    // took the Met's 2026/27 Macbeth on its own banner, and each was withdrawn because Flicks' "RBO Cinema Season 2026-27:
    // Macbeth" {Louisa Proske} ×34, title-linked to it by the Met record's original title it carries (RBO's cinema season
    // relays the Met) and taking nothing itself, denies that record as ANOTHER house's season production. That denial is
    // about the sibling's banner, not the work: two houses' stagings are two productions, and a banner wrongly learned as
    // another house denies nothing — either way it says nothing of a listing whose own banner the record bills. Left
    // unmatched, they split off the Met's film.
    val films = seasonRecords :+ F(295526, "The Metropolitan Opera - Verdi: Macbeth", 2014, "Gary Halvorson", 180, 2)
    def rbo(work: String, director: Option[String] = None) = Seq(Helios, KinoApollo).map(listing(_, s"RBO Cinema Season 2026-27: $work", director = director))
    def met(work: String) = Seq(Multikino, Rialto).map(listing(_, s"Met Opera 2026-27: $work"))
    val rboMacbeth = rbo("Macbeth", Some("Louisa Proske")).map(_.copy(originalTitle = Some("The Metropolitan Opera: Macbeth (2026)")))
    val housed     = Seq(KinoMuza, KinoMikro).map(listing(_, "The Metropolitan Opera: Macbeth"))
    val all        = rbo("Swan Lake") ++ rbo("Alice's Adventures in Wonderland") ++ met("Manon") ++ rboMacbeth ++ housed
    val r          = shipped(all, films)
    withClue(rendered(r, all)) {
      housed.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1703622)))
    }
    r.violations shouldBe 0
  }

  it should "keep the record its title names by house and season, whatever a title-linked sibling denies" in {
    // UK, run 38355584482: Vue's "MET Opera 2026-27: La Fanciulla Del West" ×81 took the Met's 2026/27 record on its own
    // banner and season, and was withdrawn because Flicks' "RBO Cinema Season 2026-27: La Fanciulla Del West" ×29 — the
    // original title Vue's feed carries, taking nothing itself — denies the record as another house's season production.
    // Its title names neither house's record alone (the season's banner is not a house of its own), so the house rule
    // does not reach it: but a listing naming its house AND its season names one production, as one house stages a work
    // once a season — any sibling's denial says which production the SIBLING is, never which the node is.
    val films = Seq(F(1703629, "The Metropolitan Opera 2026/27: La Fanciulla del West", 2027, "", 0, 3),
      F(1703631, "The Metropolitan Opera 2026/27: Manon", 2027, "", 0, 5),
      F(1702782, "Royal Ballet & Opera 2026/27: Swan Lake", 2027, "", 0, 3),
      F(1702778, "Royal Ballet & Opera 2026/27: Alice's Adventures in Wonderland", 2027, "", 0, 3))
    def rbo(work: String) = Seq(Helios, KinoApollo).map(listing(_, s"RBO Cinema Season 2026-27: $work"))
    val vue   = Seq(Multikino, Rialto).map(listing(_, "MET Opera 2026-27: La Fanciulla Del West", runtime = Some(195))
      .copy(originalTitle = Some("RBO Cinema Season 2026-27: La Fanciulla Del West")))
    val manon = Seq(KinoMuza, KinoMikro).map(listing(_, "Met Opera 2026-27: Manon"))
    val all   = vue ++ rbo("La Fanciulla Del West") ++ rbo("Swan Lake") ++ rbo("Alice's Adventures in Wonderland") ++ manon
    val r     = shipped(all, films)
    withClue(rendered(r, all)) {
      vue.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1703629)))
    }
    r.violations shouldBe 0
  }

  it should "still be withdrawn from a record of its own house that a sibling naming that house denies" in {
    // The same shape, the sibling billing the SAME house: UK's "Met Opera: La Fanciulla Del West" {Richard Jones}, this
    // season's staging, denies the Met's 2018 record the bare-banner "The Metropolitan Opera: La Fanciulla Del West" ×3
    // took on its own banner — one house's two productions, which nothing the bare-banner listing publishes tells apart.
    val films  = Seq(F(543704, "The Metropolitan Opera: La Fanciulla del West", 2018, "Gary Halvorson", 180, 3))
    val jones  = Seq(Helios, KinoApollo).map(listing(_, "Met Opera: La Fanciulla Del West", director = Some("Richard Jones")))
    val housed = Seq(KinoMuza, KinoMikro).map(listing(_, "The Metropolitan Opera: La Fanciulla Del West"))
    val r      = shipped(jones ++ housed, films)
    (jones ++ housed).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(543704)))
  }

  it should "take its own house's record of the work once the database returns it" in {
    // TMDB does file RBO's 2026/27 Manon; a search for the work and its season returns both houses'.
    val films = Seq(F(1702782, "Royal Ballet & Opera 2026/27: Swan Lake", 2027, "", 0, 3),
      F(1702778, "Royal Ballet & Opera 2026/27: Alice's Adventures in Wonderland", 2027, "", 0, 3),
      F(1702757, "Royal Ballet & Opera 2026/27: Manon", 2026, "", 0, 1),
      F(1703631, "The Metropolitan Opera 2026/27: Manon", 2027, "", 0, 5))
    def rbo(work: String) = Seq(Helios, KinoApollo).map(listing(_, s"RBO Cinema Season 2026-27: $work"))
    val rboManon = rbo("Manon")
    val r = resolve(rbo("Swan Lake") ++ rbo("Alice's Adventures in Wonderland") ++ rboManon, films)
    rboManon.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1702757))))
    r.violations shouldBe 0
  }

  "A house spelled unlike its records" should "take the house's record of the work, as its banner's other works do" in {
    // US and UK venues bill the National Theatre's broadcasts "NT Live: …"; TMDB files them as
    // "National Theatre Live: …". Which house "NT Live" is, is what its works' records say — the
    // same house bills every one of them — never a list of houses or of abbreviations.
    val films = Seq(F(1352026, "National Theatre Live: The Importance of Being Earnest", 2025, "", 0, 2),
      F(1401957, "National Theatre Live: Dr. Strangelove", 2025, "", 0, 2),
      F(1598661, "National Theatre Live: The Playboy of the Western World", 2025, "", 170, 2),
      F(36019, "The Playboy of the Western World", 1962, "Brian Desmond Hurst", 100, 5))
    def nt(work: String, runtime: Option[Int] = None) = Seq(Helios, KinoApollo).map(listing(_, s"NT Live: $work", runtime = runtime))
    val (earnest, strangelove, playboy) = (nt("The Importance of Being Earnest"), nt("Dr. Strangelove"),
      nt("The Playboy of the Western World", Some(172)))
    val hurst = listing(Rialto, "The Playboy of the Western World", Some(1962), Some("Brian Desmond Hurst"))
    val r = resolve(earnest ++ strangelove ++ playboy :+ hurst, films)
    val shown = (earnest ++ strangelove ++ playboy).map(l => r.decisionOf(l.key).render).distinct.mkString("\n")
    withClue(shown) {
      earnest.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1352026)))
      strangelove.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1401957)))
      playboy.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(1598661)))
    }
    r.decisionOf(hurst.key).film shouldBe Some(TmdbId(36019))
    r.violations shouldBe 0
  }

  it should "not take a house's record for a banner only one of whose works that house bills" in {
    // A programme banner is not a house because one of its films has a house's record: "Throwback"
    // shows Hurst's Playboy, and the National Theatre's record of the play is another film.
    val films = Seq(F(1598661, "National Theatre Live: The Playboy of the Western World", 2025, "", 170, 2),
      F(36019, "The Playboy of the Western World", 1962, "Brian Desmond Hurst", 100, 5))
    val throwback = Seq(Helios, KinoApollo).map(listing(_, "Throwback: The Playboy of the Western World"))
    val r = resolve(throwback, films)
    throwback.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(1598661)))
  }

  "A banner spelling its house" should "be that house, though another house's records bill more of its works" in {
    // PL: "Carmen | metropolitan opera: live in hd 2026/27". TMDB files no Met Carmen this season,
    // only RBO's, and both houses' Così: by co-occurrence the banner would be RBO's. Its own words
    // name the Metropolitan Opera — the house whose banner shares words no rival's does.
    val films = Seq(F(1703620, "The Metropolitan Opera 2026/27: Così fan tutte", 2026, "", 0, 5),
      F(1702775, "Royal Ballet & Opera 2026/27: Così fan tutte", 2026, "", 0, 3),
      F(1702759, "Royal Ballet & Opera 2026/27: Carmen", 2026, "", 0, 3))
    val cosi   = listing(Multikino, "Cosi fan tutte | metropolitan opera: live in hd 2026/27")
    val carmen = listing(Multikino, "Carmen | metropolitan opera: live in hd 2026/27")
    val r = resolve(Seq(cosi, carmen), films)
    withClue(r.decisionOf(cosi.key).render)(r.decisionOf(cosi.key).film shouldBe Some(TmdbId(1703620)))
    withClue(r.decisionOf(carmen.key).render)(r.decisionOf(carmen.key).film should not be Some(1702759))
    r.violations shouldBe 0
  }

  "Three films under one title" should "stay three, and a bare listing joins neither of the dated ones by title alone" in {
    val films = Seq(F(1954, "A Star Is Born", 1954, "George Cukor", 176), F(1976, "A Star Is Born", 1976, "Frank Pierson", 139),
      F(2018, "A Star Is Born", 2018, "Bradley Cooper", 136, 60))
    val old  = listing(Multikino, "A Star Is Born", Some(1954), Some("George Cukor"))
    val mid  = listing(Rialto, "A Star Is Born", Some(1976), Some("Frank Pierson"))
    val cur  = Seq(Helios, KinoApollo).map(listing(_, "A Star Is Born", Some(2018), Some("Bradley Cooper")))
    val bare = listing(KinoMuza, "A Star Is Born")
    val r = resolve(Seq(old, mid, bare) ++ cur, films)
    Seq(old, mid, cur.head).map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(1954)), Some(TmdbId(1976)), Some(TmdbId(2018)))
    together(r, old, cur.head) shouldBe false
    together(r, bare, old) shouldBe false
    together(r, bare, mid) shouldBe false
    r.violations shouldBe 0
  }

  "A sequel's listing" should "take the sequel, not the original its title's words decorate" in {
    // US, the recorded "The Texas Chainsaw Massacre 2" ×4 (labelled 16337; old pipeline and
    // resolver both filed it on the 1974 original): every venue credits Tobe Hooper, who directed
    // both, so the venues' own facts "backed" the original its title decorates.
    // TMDB's records, with the alternative titles that decide the title relations: the original's
    // "The Texas Chainsaw Massacre" (which the sequel's title decorates) and the sequel's "The
    // Texas Chainsaw Massacre 2 - UC" (of which the listing's title is a fragment).
    val films = Seq(F(30497, "The Texas Chain Saw Massacre", 1974, "Tobe Hooper", 83, 12, Seq("Leatherface", "The Texas Chainsaw Massacre")),
      F(16337, "The Texas Chainsaw Massacre Part 2", 1986, "Tobe Hooper", 100, 12.75, Seq("The Texas Chainsaw Massacre 2 - UC", "TCM 2")),
      F(609, "Poltergeist", 1982, "Tobe Hooper", 114, 30))
    val sequel = Seq(Multikino, Helios, KinoApollo, KinoMuza).map(listing(_, "The Texas Chainsaw Massacre 2", None, Some("Tobe Hooper"), Some(101)))
    // The title search finds the sequel; the director's filmography reaches the original.
    val r = IdentityResolver.resolve(sequel, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(r.decisionOf(sequel.head.key).render) {
      sequel.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(16337)))
    }
  }

  it should "take the instalment its number names over an earlier one whose crew it credits" in {
    // PL, Kinoteka's recorded "Niesamowite przygody skarpetek 4. Do roboty! – zestaw | Młode
    // Horyzonty" (original title the part-4 record's, 55 minutes, crediting animators): TMDB credits
    // them on the 2025 first set, which the resolver took on that credit; part 4's record (2026, 55
    // minutes) credits nobody. The title numbers part 4 as its record does.
    val films = Seq(F(1447108, "Niesamowite przygody skarpetek", 2025, "Mateusz Kmieć", 55, 1.2),
      F(1735319, "Niesamowite przygody skarpetek 4. Do roboty!", 2026, "", 55, 0.8))
    val set = listing(Multikino, "Niesamowite przygody skarpetek 4. Do roboty! – zestaw | Młode Horyzonty", None, Some("Mateusz Kmieć"), Some(55))
      .copy(originalTitle = Some("Niesamowite przygody skarpetek 4. Do roboty!"))
    val d = shipped(Seq(set), films).decisionOf(set.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(1735319)))
    // The first set's own listing keeps it: no record numbers an instalment its title does not.
    val first = listing(Helios, "Niesamowite przygody skarpetek", None, Some("Mateusz Kmieć"), Some(55))
    thePoint {
      shipped(Seq(first), films).decisionOf(first.key).film shouldBe Some(TmdbId(1447108))
    }
  }

  it should "leave a title whose number is its name, and a remake, on their films" in {
    val films = Seq(F(844, "2046", 2004, "Wong Kar-wai", 129), F(9, "9 to 5", 1980, "Colin Higgins", 109),
      F(1977, "Suspiria", 1977, "Dario Argento", 99, 20), F(2018, "Suspiria", 2018, "Luca Guadagnino", 152, 15))
    val listings = Seq(listing(Multikino, "2046", Some(2004), Some("Wong Kar-wai")), listing(Helios, "9 to 5", Some(1980), Some("Colin Higgins")),
      listing(KinoApollo, "Suspiria", Some(2018), Some("Luca Guadagnino")), listing(KinoMuza, "Suspiria", Some(1977), Some("Dario Argento")))
    val r = resolve(listings, films)
    listings.map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(844)), Some(TmdbId(9)), Some(TmdbId(2018)), Some(TmdbId(1977)))
  }

  "A listing that publishes only its title" should "follow its title family's clear majority film, not the database's ranking" in {
    // US Landmark Ritz Five's bare "Sense and Sensibility" (and UK Everyman's "Relaxed Screening:
    // …"): the credited siblings are split between the current release and Ang Lee's 1995 film,
    // which TMDB ranks first. The bare listing's own vote took the 1995 film on that ranking.
    val films = Seq(F(4584, "Sense and Sensibility", 1995, "Ang Lee", 136, 20), F(1503762, "Sense and Sensibility", 2026, "Georgia Oakley", 132, 10))
    val current = Seq(Helios, KinoApollo, Rialto, CharlieMonroe, CinemaCityKinepolis, KinoPalacowe, CinemaCityPoznanPlaza,
      CinemaCityWroclavia, CinemaCityKorona).map(listing(_, "Sense and Sensibility", Some(2026), Some("Georgia Oakley")))
    val lee     = listing(Multikino, "Sense and Sensibility", Some(1995), Some("Ang Lee"))
    val bare    = listing(KinoMuza, "Sense and Sensibility")
    val relaxed = listing(KinoBulgarska, "Relaxed Screening: Sense and Sensibility")
    val r = resolve(current ++ Seq(lee, bare, relaxed), films)
    withClue(rendered(r, (current.head +: Seq(lee, bare, relaxed)))) {
      r.decisionOf(current.head.key).film shouldBe Some(TmdbId(1503762))
      r.decisionOf(lee.key).film shouldBe Some(TmdbId(4584))
      r.decisionOf(bare.key).film shouldBe Some(TmdbId(1503762))
      r.decisionOf(relaxed.key).film shouldBe Some(TmdbId(1503762))
    }
    r.violations shouldBe 0
  }

  it should "keep its own vote when the family is too thin to outweigh it" in {
    // UK, 78 Cineworld venues' bare "The Omen" (the 1976 film's 50th-anniversary re-release)
    // beside 2 venues crediting Donner's 1976 film and 4 crediting the 2006 remake: 4 of the
    // family's 84 venues is no majority, and the bare listings vote on their own evidence.
    val films = Seq(F(794, "The Omen", 1976, "Richard Donner", 111, 20), F(806, "The Omen", 2006, "John Moore", 110, 10))
    val donner   = Seq(Multikino, Rialto).map(listing(_, "The Omen", Some(1976), Some("Richard Donner")))
    val moore    = Seq(Helios, KinoApollo, CinemaCityKinepolis, KinoPalacowe).map(listing(_, "The Omen", Some(2006), Some("John Moore")))
    val chain    = Seq(KinoMuza, KinoBulgarska, CharlieMonroe, CinemaCityPoznanPlaza, CinemaCityWroclavia, CinemaCityKorona,
      MultikinoPasazGrunwaldzki, HeliosMagnolia, HeliosAlejaBielany).map(listing(_, "The Omen"))
    val r = resolve(donner ++ moore ++ chain, films)
    withClue(r.decisionOf(chain.head.key).render) {
      r.decisionOf(donner.head.key).film shouldBe Some(TmdbId(794))
      r.decisionOf(moore.head.key).film shouldBe Some(TmdbId(806))
      chain.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(794)))
    }
    r.violations shouldBe 0
  }

  it should "take the one film a unanimous family's titles carry it as a delimited piece of, at two venues or more" in {
    // DE, Kino im Filmhaus' and Méliès Göttingen's bare "Mein Sommer mit Nonna" beside eleven venues' "Gioia mia - Mein
    // Sommer mit Nonna" (nine here), each taking Milani's 2025 film by its original title: TMDB's German title says "bei", so the bare
    // title's own search finds nothing, and with one film in the family no majority lent it.
    val films = Seq(F(1510325, "Mein Sommer bei Nonna", 2025, "Riccardo Milani", 107, 5, original = Some("Gioia mia")))
    val houses    = Seq(Multikino, Helios, KinoApollo, Rialto, CharlieMonroe, CinemaCityKinepolis, CinemaCityPoznanPlaza, CinemaCityWroclavia,
      CinemaCityKorona)
    val decorated = houses.map(listing(_, "Gioia mia - Mein Sommer mit Nonna", Some(2025)))
    val bare      = Seq(KinoMuza, KinoBulgarska).map(listing(_, "Mein Sommer mit Nonna"))
    val r = resolve(decorated ++ bare, films)
    withClue(rendered(r, (decorated.head +: bare))) {
      decorated.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1510325)))
      bare.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1510325)))
    }
    // One venue's decorated billing is one venue's say.
    val alone = resolve(decorated.take(1) ++ bare.take(1), films)
    alone.decisionOf(bare.head.key).film shouldBe None
    // A title of one word takes it only when that word is the film's very title.
    val word = houses.map(listing(_, "Gioia mia - Nonnina", Some(2025)))
    val nonna = listing(KinoMuza, "Nonnina")
    val worded = resolve(word :+ nonna, films)
    thePoint {
      withClue(worded.decisionOf(nonna.key).render) {
        worded.decisionOf(word.head.key).film shouldBe Some(TmdbId(1510325))
        worded.decisionOf(nonna.key).film shouldBe None
      }
    }
  }

  it should "not take a house's season production from siblings whose titles name the season it does not" in {
    // PL, Kino Amok's bare "Manon" (it lists the Met's broadcasts bare) beside 16 Multikino
    // venues' "Royal Ballet and Opera Sezon Kinowy 2026-27: Manon" and Kino Kijów's "OPERA
    // 2026/2027 - MANON" (the Met's): a season names a house's production, and a bare title
    // names no house, so the siblings' venues say nothing about which one it is.
    val films = Seq(F(1702757, "Royal Ballet & Opera 2026/27: Manon", 2026, "", 0, 1), F(1703631, "The Metropolitan Opera 2026/27: Manon", 2027, "", 0, 1),
      F(132332, "Manon", 1949, "Henri-Georges Clouzot", 100, 3), F(2, "Manon", 2013, "Someone Else", 90, 2), F(3, "Manon", 1974, "A Third", 95, 1))
    val rbo  = Seq(Multikino, Helios, KinoApollo, Rialto, CharlieMonroe, CinemaCityKinepolis, KinoPalacowe, CinemaCityPoznanPlaza, CinemaCityWroclavia)
      .map(listing(_, "Royal Ballet and Opera Sezon Kinowy 2026-27: Manon"))
    val met  = listing(CinemaCityKorona, "The Metropolitan Opera 2026/27: Manon")
    val bare = listing(KinoMuza, "Manon")
    val r = IdentityResolver.resolve(rbo ++ Seq(met, bare), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, (Seq(rbo.head, met, bare)))) {
      r.decisionOf(rbo.head.key).film shouldBe Some(TmdbId(1702757))
      r.decisionOf(met.key).film shouldBe Some(TmdbId(1703631))
      r.decisionOf(bare.key).film should not be Some(1702757)
    }
  }

  "Two listings stating years decades apart" should "stay apart when no film ties them: 'It (1990)' is not 'IT (2017)'" in {
    val films = Seq(F(346364, "It", 2017, "Andy Muschietti", 135, 90))
    val old = listing(Multikino, "It (1990)", Some(1990))
    val cur = listing(Helios, "IT (2017)", Some(2017))
    val r = resolve(Seq(old, cur), films)
    r.decisionOf(cur.key).film shouldBe Some(TmdbId(346364))
    together(r, old, cur) shouldBe false
  }

  "A title contained in another" should "not join it: 'Zärtlich kreist die Faust' is not Murnau's 'Faust'" in {
    val films = Seq(F(10728, "Faust", 1926, "F.W. Murnau", 116), F(5, "Zärtlich kreist die Faust", 1990, "Christoph Böll", 90))
    val faust = listing(Multikino, "Faust", Some(1926), Some("F.W. Murnau"))
    val other = listing(Helios, "Zärtlich kreist die Faust", Some(1990))
    val r = resolve(Seq(faust, other), films)
    together(r, faust, other) shouldBe false
    r.decisionOf(faust.key).film shouldBe Some(TmdbId(10728))
  }

  "'It Ends with Us'" should "not land on 'It Ends'" in {
    val films = Seq(F(1079091, "It Ends with Us", 2024, "Justin Baldoni", 130, 80), F(1422011, "It Ends", 2025, "Alexander Ullom", 89, 2))
    val us   = listing(Multikino, "It Ends with Us", Some(2024), Some("Justin Baldoni"), Some(130))
    val ends = listing(Helios, "It Ends", Some(2025), Some("Alexander Ullom"), Some(89))
    val r = resolve(Seq(us, ends), films)
    together(r, us, ends) shouldBe false
    r.decisionOf(us.key).film shouldBe Some(TmdbId(1079091))
    r.decisionOf(ends.key).film shouldBe Some(TmdbId(1422011))
  }

  "Group-level voting" should "match a cluster by its members' POOLED evidence when no member's own evidence can" in {
    // One member publishes only the year (four films that year), the other only the runtime
    // (two films that length, decades apart). Together they name one film.
    val films = Seq(F(1, "Pressure", 2025, "Anthony Maras", 120, 20), F(2, "Pressure", 2025, "Someone Else", 90, 40),
      F(5, "Pressure", 2025, "A Third", 100, 20), F(6, "Pressure", 2025, "A Fourth", 95, 20),
      F(3, "Pressure", 1990, "Third Person", 120, 30))
    val byYear    = listing(Multikino, "Pressure", Some(2025))
    val byRuntime = listing(Helios, "Pressure", runtime = Some(120))
    val r = resolve(Seq(byYear, byRuntime), films)
    together(r, byYear, byRuntime) shouldBe true
    r.decisionOf(byYear.key).film shouldBe Some(TmdbId(1))
    r.decisionOf(byYear.key).basis shouldBe ResolverDecision.Basis.PooledMatch
    val off = IdentityResolver.resolveWith(Seq(byYear, byRuntime), new FilmTable(films, normalizer), normalizer, weights, IdentityResolver.Mutation.NoVoting)
    thePoint {
      off.decisionOf(byYear.key).film shouldBe None
    }
  }

  /** Candyman, which TMDB's search does not return: a credited listing and two bare siblings, and
   *  the two other films walking Bernard Rose's filmography reaches. */
  private object Candyman {
    val walked   = Seq(F(353927, "Inside Out 4", 1992, "Bernard Rose", 99, 3), F(2, "Paperhouse", 1988, "Bernard Rose", 92, 5))
    val credited = listing(Multikino, "Candyman (1992)", director = Some("Bernard Rose"))
    val bare     = Seq(Helios, KinoApollo).map(listing(_, "Candyman"))
  }

  "The pooled vote" should "not choose a walked film whose rival the listing's own facts fit better" in {
    // An event whose title only mentions the film it screens, crediting the director and a
    // runtime: TMDB's search names nothing, the director's filmography reaches two films. The
    // listing's title shares a word with the less popular one; popularity alone must not hand it
    // the other.
    val walked = Seq(F(108, "Blue", 1993, "Krzysztof Kieślowski", 100, 3), F(110, "Red", 1994, "Krzysztof Kieślowski", 99, 40))
    val event  = listing(KinoMuza, "Cinematographers: a Blue evening", director = Some("Krzysztof Kieślowski"), runtime = Some(100))
    val r = resolve(Seq(event), walked)
    withClue(r.decisionOf(event.key).render)(r.decisionOf(event.key).film should not be Some(110))
  }

  it should "still take a walked film its facts fit as well as any rival's, when the calibration rates it higher" in {
    // PL, the Polish title of a documentary TMDB's search does not return: year and director fit
    // both of the director's films that year; the calibration (their standing) prefers one.
    val walked = Seq(F(431444, "The Curious World of Hieronymus Bosch", 2016, "David Bickerstaff", 90, 8),
      F(381710, "Goya: Visions of Flesh and Blood", 2016, "David Bickerstaff", 90, 3))
    val credited = listing(KinoMuza, "Osobliwy świat Hieronymusa Boscha", Some(2016), Some("David Bickerstaff"), Some(87))
    val r = resolve(Seq(credited), walked)
    withClue(r.decisionOf(credited.key).render)(r.decisionOf(credited.key).film shouldBe Some(TmdbId(431444)))
  }

  it should "still take the one walked film the pooled facts single out, though no title names it" in {
    // PL, the Polish title of a foreign film TMDB's search does not return: one listing credits the
    // director (whose two films its facts alone cannot tell apart), a sibling publishes the year.
    // Pooled, only one of the director's films fits — the walk reached it, the facts chose it.
    val films    = Seq(F(677558, "The Last Whale Singer", 2025, "Reza Memari", 91, 5), F(2, "Jonah's Voyage", 2012, "Reza Memari", 91, 8))
    val credited = listing(Multikino, "Vincent. Legenda oceanu", director = Some("Reza Memari"))
    val dated    = listing(Helios, "Vincent. Legenda oceanu", Some(2025))
    val r = resolve(Seq(credited, dated), films)
    withClue(r.decisionOf(credited.key).render) {
      Seq(credited, dated).map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(2)(Some(TmdbId(677558)))
      r.decisionOf(credited.key).basis shouldBe ResolverDecision.Basis.PooledMatch
    }
  }

  it should "not choose a film only a director's filmography reached (known issue)" in {
    // TMDB's search has no "Candyman"; walking Bernard Rose's filmography turns up two other films,
    // whose director agrees with the credited listing and whose titles name nothing. The listing's
    // facts fit both equally (a title's bracket year only agrees, never denies), so the calibration's
    // preference decides — the same shape that rightly picks a documentary among its director's
    // films of one year. Telling them apart needs the bracket year to deny, which it does not yet.
    import Candyman.*
    val r = resolve(credited +: bare, walked)
    pendingUntilFixed {
      (credited +: bare).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe None))
    }
  }

  it should "find the film the title names once the database has it, whatever the walk reached" in {
    import Candyman.*
    val named = resolve(credited +: bare, walked :+ F(9529, "Candyman", 1992, "Bernard Rose", 99, 20))
    (credited +: bare).map(l => named.decisionOf(l.key).film) shouldBe Seq.fill(3)(Some(TmdbId(9529)))
    named.violations shouldBe 0
  }

  "The database's ranking priors" should "lend confidence to a film the listing's own facts pick, never withdraw it" in {
    // The venue credits the director and nothing else; the film is the least popular of
    // ten same-titled ones, ranks last in TMDB's search and no other venue lists it. Every signal
    // against it is TMDB's ranking or the family's count — none is a fact — and the facts rule the
    // nine namesakes out, so the ranking is no reason to leave the listing unmatched.
    val films = F(1, "Solo", 2019, "Hugo Stuven", 98, 0.2) +:
      (2 to 10).map(i => F(i, "Solo", 1960 + 6 * i, s"Director $i", 80 + 5 * i, 10.0 * i))
    val credited = listing(Rialto, "Solo", director = Some("Hugo Stuven"))
    val d = IdentityResolver.resolve(Seq(credited), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(credited.key)
    withClue(d.render) {
      d.film shouldBe Some(TmdbId(1))
      d.basis shouldBe ResolverDecision.Basis.OwnMatch
      IdentityCalibration.resolver.showsRatings(d.confidence) shouldBe true
      d.explanation.head should include ("ranking priors lending")
    }
  }

  it should "still leave a listing unmatched when they are all that separates two namesakes its facts fit alike" in {
    // Both films are 2019 and the listing publishes only the year: its facts cannot tell them
    // apart, so TMDB's ranking is the only separator, and it keeps its full weight.
    val films = Seq(F(1, "Solo", 2019, "Hugo Stuven", 98, 0.2), F(2, "Solo", 2019, "Someone Else", 90, 0.3),
      F(3, "Solo", 1996, "Norberto Barba", 94, 30), F(4, "Solo", 1972, "A Third", 88, 20))
    val dated = listing(Rialto, "Solo", year = Some(2019))
    val d = IdentityResolver.resolve(Seq(dated), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(dated.key)
    withClue(d.render)(d.film shouldBe None)
  }

  /** A film TMDB holds no record of — PL "Kuźma", "Superfutrzak" — is taken from the FALLBACK source when no TMDB film
   *  was, and only on a fact the listing publishes: its director, or its very year. A bare title, a year against the
   *  record, or a TMDB film of that title its facts leave standing falls back to nothing; of two IMDb namesakes, the one
   *  its year names. */
  "A listing no TMDB film was taken for" should "fall back to the IMDb film its facts corroborate, and to none otherwise" in {
    val kuzma = F(9900001, "Kuźma", 2025, "Anna Nowak", 88, imdbOnly = true)
    def fallbackOf(l: Listing, films: Seq[F]) = { val d = resolve(Seq(l), films).decisionOf(l.key); withClue(d.render)(d.film shouldBe None); d.fallback.map(_.id) }
    fallbackOf(listing(KinoMuza, "Kuźma", director = Some("Anna Nowak")), Seq(kuzma)) shouldBe Some("tt9900001")
    fallbackOf(listing(KinoMuza, "Kuźma", year = Some(2025)), Seq(kuzma)) shouldBe Some("tt9900001")
    fallbackOf(listing(KinoMuza, "Kuźma"), Seq(kuzma)) shouldBe None
    fallbackOf(listing(KinoMuza, "Kuźma", year = Some(1990)), Seq(kuzma)) shouldBe None
    fallbackOf(listing(KinoMuza, "Kuźma", director = Some("Anna Nowak")), Seq(kuzma, F(41, "Kuźma", 1970, "", 0), F(42, "Kuźma", 1981, "", 0))) shouldBe None
    val older = F(9800002, "Kuźma", 1999, "Jan Kowalski", 95, imdbOnly = true)
    thePoint {
      fallbackOf(listing(KinoMuza, "Kuźma", year = Some(1999)), Seq(kuzma, older)) shouldBe Some("tt9800002")
    }
  }

  /** A fallback film whose IMDb record is not answered yet is only its suggestion's title and year — no credit, no
   *  running time to rule it out — so nothing falls back to it until its record is filed (the fill asks it; its filing
   *  re-resolves the family). Prod's first ticks after the deploy held every IMDb record unasked. */
  it should "fall back to no film whose IMDb record is not answered yet" in {
    val kuzma = F(9900001, "Kuźma", 2025, "Anna Nowak", 88, imdbOnly = true)
    val table = new FilmTable(Seq(kuzma), normalizer)
    val unanswered = WithheldLookups.withholding(table) { case vocabulary.Question.FilmRecord(id) => FallbackIds.isFallback(id); case _ => false }
    val bare = listing(KinoMuza, "Kuźma", year = Some(2025))
    val d = IdentityResolver.resolve(Seq(bare), unanswered, normalizer, ResolveInputs.Unpinned.copy(calibration = weights)).decisionOf(bare.key)
    withClue(d.render)((d.film, d.fallback) shouldBe ((None, None)))
  }

  /** UK Cineworld's "Royal Ballet and Opera: Tosca" ×123 (Oliver Mears) fell back to IMDb's record of the 2025/26
   *  production — which TMDB holds too, as "Royal Ballet & Opera 2025/26: Tosca", unlinked to IMDb's id — while its own
   *  runtime left that TMDB film below the cut. A TMDB film the title names, or crediting its director, that no fact rules
   *  out is one TMDB knows the listing may be: its rules not taking it is no licence to take a fallback in its place. */
  it should "fall back to nothing while a TMDB film its title names or its director credits stands undenied" in {
    val imdbs = F(9810381, "Royal Ballet and Opera: Tosca", 2025, "Oliver Mears", 210, imdbOnly = true)
    val seasons = Seq(F(1482356, "Royal Ballet & Opera 2025/26: Tosca", 2025, "Oliver Mears", 195, 0.3, searched = false),
      F(1702784, "Royal Ballet & Opera 2026/27: Tosca", 2027, "Oliver Mears", 205, 0.3, searched = false))
    val d = IdentityResolver.resolve(Seq(listing(KinoMuza, "Royal Ballet and Opera: Tosca", director = Some("Oliver Mears"), runtime = Some(210))),
      new FilmTable(imdbs +: seasons, normalizer), normalizer, ResolveInputs.Unpinned).decisions.head
    withClue(d.render)((d.film, d.fallback) shouldBe ((None, None)))
  }

  /** A no-match whose own evidence still prefers one film — below the rating cut, its facts favouring it over every
   *  namesake — names it as the film it LEANS to, the one a card may keep an earlier answer's ratings of: PL "Tatarak"
   *  read 18.4% for Wajda's 2009 film beside the 1965 one. Two namesakes only an IMDb lookup found, alike in all but
   *  their credit, or a double bill, lean to none. */
  "A no-match" should "name the one film its evidence leans to, and none on a tie or a double bill" in {
    val films = Seq(F(1, "Tatarak", 2009, "Andrzej Wajda", 85, 1), F(2, "Tatarak", 1965, "Someone Else", 75, 0.3),
      F(3, "Lalka", 1968, "Wojciech Has", 159, 1, searched = false), F(4, "Lalka", 1968, "Another Has", 150, 1, searched = false))
    val lean   = listing(KinoMuza, "Tatarak")
    val tie    = listing(KinoMuza, "Lalka")
    val bill   = listing(KinoMuza, "Tatarak + Lalka")
    val r      = IdentityResolver.resolve(Seq(lean, tie, bill), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    def of(l: Listing) = { val d = r.decisionOf(l.key); withClue(d.render)(d.film shouldBe None); d }
    thePoint {
      of(lean).leaning shouldBe Some(ResolverDecision.Leaning(TmdbId(1), 1))
      of(tie).leaning shouldBe None
      of(bill).leaning shouldBe None
    }
  }

  /** TMDB's vote on a no-match ([[ClusterDecisionFacts.candidate]], what the agreement stage's TMDB voter reads:
   *  `HeldLookups.voteOn`) is its best-ranked undenied candidate -- even where its evidence leans to none, two namesakes
   *  alike in all but their credit -- and none for a cluster that took a film: that vote is its take; nor where its best
   *  is untaken, a film the billing names only by the event it joins ("+ Q&A": Q & A, 1990). */
  it should "name its best-ranked candidate as TMDB's vote, a tie's too, and none once a film is taken or its best is untaken" in {
    val films = Seq(F(3, "Lalka", 1968, "Wojciech Has", 159, 1, searched = false), F(4, "Lalka", 1968, "Another Has", 150, 1, searched = false),
      F(5, "Ziemia", 1975, "Andrzej Wajda", 170, 1), F(6, "Q & A", 1990, "Sidney Lumet", 132, 3.0))
    val tie     = listing(KinoMuza, "Lalka")
    val taken   = listing(KinoMuza, "Ziemia", year = Some(1975), director = Some("Andrzej Wajda"))
    val evening = listing(KinoMuza, "Zupełnie Nieznany Wieczór + Q&A")
    val r       = IdentityResolver.resolve(Seq(tie, taken, evening), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    val Seq(untied, took, event) = Seq(tie, taken, evening).map(l => r.decisionOf(l.key))
    withClue(untied.render)((untied.film, untied.leaning) shouldBe ((None, None)))
    withClue(took.render)(took.film shouldBe Some(TmdbId(5)))
    withClue(event.render)((event.film, event.render.contains(services.identity.measures.Scored.EventNamed)) shouldBe ((None, true)))
    thePoint {
      (untied.candidate, took.candidate, event.candidate) shouldBe ((Some(ResolverDecision.Leaning(TmdbId(3), 3)), None, None))
    }
  }

  /** PL Kino 1410 bills the Met's relays "Carmen | metropolitan opera: live in hd 2026/27": TMDB holds no Met 2026/27
   *  Carmen, but Royal Ballet & Opera's of that season, and the banner — learned only from the RBO records its works
   *  reached — was RBO's, so its season production was taken. Its "Makbet" bills the Met's "Macbeth" in another language
   *  ([[StageRelays.stageBilling]]): the banner is the Met, and RBO's Carmen another house's production. */
  "A season relay's banner" should "be the house it bills a stage work under in another language, not the other house of its works" in {
    val films = Seq(F(1702759, "Royal Ballet & Opera 2026/27: Carmen", 2026, "Damiano Michieletto", 200, 0.5),
      F(1703622, "The Metropolitan Opera 2026/27: Macbeth", 2026, "", 0, 0.5))
    val carmen = listing(KinoMuza, "Carmen | metropolitan opera: live in hd 2026/27")
    val makbet = listing(KinoMuza, "Makbet | metropolitan opera: live in hd 2026/27")
    val r = IdentityResolver.resolve(Seq(carmen, makbet), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(r.decisionOf(makbet.key).render)(r.decisionOf(makbet.key).film shouldBe Some(TmdbId(1703622)))
    withClue(r.decisionOf(carmen.key).render)(r.decisionOf(carmen.key).film shouldBe None)
  }

  "A listing the evidence cannot place" should "stay unmatched, and say which candidate it refused" in {
    val films = Seq(F(1, "Opętanie", 1981, "Andrzej Żuławski", 124), F(2, "Opętanie", 1973, "Someone Else", 90))
    val bare = listing(Multikino, "Opętanie")
    val d = resolve(Seq(bare), films).decisionOf(bare.key)
    d.film shouldBe None
    d.basis shouldBe ResolverDecision.Basis.BelowThreshold
    d.explanation.exists(_.startsWith("best rejected candidate")) shouldBe true
  }

  private def shipped(listings: Seq[Listing], films: Seq[F]): Resolution =
    IdentityResolver.resolve(listings, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)

  "A bare listing that no fact of its own corroborates" should "keep its exact title's film when nothing speaks against it" in {
    // PL "Eliminacja" at small venues billing nothing but the title: the current release, the take the venues mean
    val films = Seq(F(1284046, "Eliminacja", 2026, "Jan Kowalski", 101, 30))
    val l = listing(Multikino, "Eliminacja")
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(1284046)))
  }

  it should "take the film its cluster's listing billed under the same title credits" in {
    // a bare listing beside one crediting the year and director under the very title is that cluster's film
    val films = Seq(F(585216, "Escape Room 2", 2021, "Adam Robitel", 88, 40), F(1573952, "Escape Room 2", 2026, "Hèctor Claramunt", 88, 2))
    val bare  = listing(Multikino, "Escape Room 2")
    val dated = listing(Helios, "Escape Room 2", Some(2026), Some("Hèctor Claramunt"))
    val r = shipped(Seq(bare, dated), films)
    withClue(rendered(r, Seq(bare, dated)))(r.decisionOf(bare.key).film shouldBe Some(TmdbId(1573952)))
  }

  "A bare title heading a subtitled film its family's nodes take on their own facts" should "be that film's namesake, unless a node evidences the film the bare title names whole" in {
    // [[Corroboration.headedBy]]: "Avatar" heads "Avatar: Fire and Ash". Two venues bill the sequel by its head alone,
    // dated and timed (two nodes, so two nodes of the family take it on their own facts, as DE's 23 venues linking
    // Hufnagel's "Lieblingsmenschen - Die außergewöhnliche Freundschaft von Agnes & Amir" under its head). A bare
    // "Avatar" nothing of its own places is then as much the sequel as the 2009 film, and stays unmatched.
    val films   = Seq(F(19995, "Avatar", 2009, "James Cameron", 162, 60), F(83533, "Avatar: Fire and Ash", 2025, "James Cameron", 197, 90))
    val bare    = listing(Multikino, "Avatar")
    val sequel  = Seq(listing(Helios, "Avatar", Some(2025), Some("James Cameron"), Some(197)), listing(KinoApollo, "Avatar", Some(2025), None, Some(197)))
    def takes(listings: Seq[Listing], expected: Option[TmdbId]*) = {
      val r = shipped(listings, films)
      withClue(rendered(r, listings))(listings.map(l => r.decisionOf(l.key).film) shouldBe expected)
    }
    takes(bare +: sequel, None, Some(TmdbId(83533)), Some(TmdbId(83533)))
    // A node dating the 2009 film under the bare title evidences the re-release in the family: the bare title names it
    // whole, the sequel only by its head, so the re-release keeps its take — the head stands only against a take no
    // node evidences.
    val reissue = listing(KinoMikro, "Avatar", Some(2009), Some("James Cameron"))
    thePoint {
      takes(Seq(bare, reissue) ++ sequel, Some(TmdbId(19995)), Some(TmdbId(19995)), Some(TmdbId(83533)), Some(TmdbId(83533)))
    }
  }

  "A feed's TMDB link in a resolve whose films are a family's own numbers" should "corroborate none of them" in {
    // [[Corroboration.facts]]' "feed id": a family numbers its films as its resolve meets them
    // (`agreement.FamilyLookups`), so a Cineamo link's TMDB id 1 names no film of it — read as one, it vouched for the
    // family's film number 1 and kept a bare "Avatar" the sequel's two dated nodes refuse it (the Avatar case above).
    val films  = Seq(F(1, "Avatar", 2009, "James Cameron", 162, 60), F(2, "Avatar: Fire and Ash", 2025, "James Cameron", 197, 90))
    val bare   = listing(Multikino, "Avatar").copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "1m")))
    val sequel = Seq(listing(Helios, "Avatar", Some(2025), Some("James Cameron"), Some(197)), listing(KinoApollo, "Avatar", Some(2025), None, Some(197)))
    def take(tmdbNumbered: Boolean) = {
      val r = IdentityResolver.resolve(bare +: sequel, new FilmTable(films, normalizer, tmdbNumbered), normalizer, ResolveInputs.Unpinned)
      withClue(r.decisionOf(bare.key).render)(r.decisionOf(bare.key).film)
    }
    take(tmdbNumbered = true) shouldBe Some(TmdbId(1)) // TMDB's numbers: the feed's link is the bare title's own fact
    take(tmdbNumbered = false) shouldBe None
  }

  "A director credited in another script" should "be the listing's when its person search, by the listing's own spelling, reaches the film" in {
    // PL "Spragnieni miłości" [2000] {Wong Kar Wai}: TMDB's Polish credits write him 王家衛 (film 843, recording
    // 36807940234); transliterated, that reads "Wang Jiawei", a different person, and vetoed the film. TMDB's person
    // search for "Wong Kar Wai" finds him and his filmography holds 843. PL, DE and ES held 41 listings so.
    val mood   = F(843, "Spragnieni miłości", 2000, "王家衛", 98, directorAliases = Seq("Wong Kar Wai"))
    val rival  = F(9001, "Spragnieni miłości", 1987, "Someone Else", 90, 3)
    val credited = listing(Rialto, "Spragnieni miłości", Some(2000), Some("Wong Kar Wai"), Some(98))
    val d = shipped(Seq(credited), Seq(mood, rival)).decisionOf(credited.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(843)))
    // only a script gap the person search bridges moves: two Latin names that differ stay what they were
    IdentityMeasures.creditedBySearch(Map("director" -> Category("different"))) shouldBe
      Map("director" -> Category("different"))
    IdentityMeasures.creditedBySearch(Map("director" -> Category("incomparable"))) shouldBe
      Map("director" -> Category("same_person"))
  }

  "A double bill crediting both its works' directors" should "be neither film, as is the same bill crediting one" in {
    // UK, 2026-10-02: "We're Going on a Bear Hunt + The Tiger Who Came to Tea" {Joanna Harrison, Robin Shaw} ×133 was
    // joined by its title to the same bill crediting Harrison alone — which IS Bear Hunt — and took that film.
    val films = Seq(F(431591, "We're Going on a Bear Hunt", 2016, "Joanna Harrison", 32), F(644120, "The Tiger Who Came to Tea", 2019, "Robin Shaw", 24))
    val both  = Seq(Rialto, KinoApollo).map(v => listing(v, "We're Going on a Bear Hunt + The Tiger Who Came to Tea").copy(directors = Seq("Joanna Harrison", "Robin Shaw")))
    val one   = Seq(Multikino, KinoMikro).map(v => listing(v, "We're Going on a Bear Hunt + The Tiger Who Came to Tea", director = Some("Joanna Harrison")))
    val r = shipped(both ++ one, films)
    withClue(rendered(r, (both ++ one))) {
      // crediting one work's director leaves it a double programme: neither film either (user rule)
      one.map(l => r.decisionOf(l.key).film) shouldBe Seq(None, None)
      both.map(l => r.decisionOf(l.key).film) shouldBe Seq(None, None)
    }
  }

  "A double bill joined by a spaced \"//\"" should "be neither film, while one film's two titles joined so stay that film" in {
    // DE Filmhaus Kino Köln "SHINJUKUY BOYS // THE FISH WITH ONE SLEEVE" (judged 10-13: Shinjuku Boys and The Fish with
    // One Sleeve, a double bill) was served as 797140 by its second work's English title
    val fish   = F(797140, "片袖の魚", 2021, "Kahori Higashi", 34, 2, original = Some("片袖の魚"), alternatives = Seq("The Fish with One Sleeve"))
    val bill   = listing(KinoMuza, "SHINJUKUY BOYS // THE FISH WITH ONE SLEEVE")
    val d = shipped(Seq(bill), Seq(fish)).decisionOf(bill.key)
    withClue(d.render)(d.film shouldBe None)
    // Central im Bürgerbräu's and Ostpassagen's own two titles of one film (base takes on recording 528)
    def oneFilm(title: String, film: Film) = !MultiFilmBill.slashesAnotherWork(MeasuredListing(title, Some(title)), film)
    thePoint {
      oneFilm("DIE VENUS VON PARIS // LA VÉNUS ÉLECTRIQUE", Film("La Vénus électrique", None, Seq("Die Venus von Paris"))) shouldBe true
      oneFilm("La Haine // Hass", Film("Hass", Some("La Haine"))) shouldBe true
      // a translated piece its record files under no title of its: the other piece is its original title (recording 38713274617)
      oneFilm("DOWN AND OUT IN PARIS // À PIED D'ŒUVRE", Film("À pied d’œuvre", Some("À pied d’œuvre"))) shouldBe true
      oneFilm("DE GAULLE - ZEIT DES WIDERSTANDS // LA BATAILLE DE GAULLE: L'ÂGE FER",
        Film("La bataille de Gaulle - partie 1 : L'âge de fer", Some("La bataille de Gaulle - partie 1 : L'âge de fer"))) shouldBe true
      oneFilm("SHINJUKUY BOYS // THE FISH WITH ONE SLEEVE", Film("片袖の魚", Some("片袖の魚"), Seq("The Fish with One Sleeve"))) shouldBe false
      oneFilm("Kino//Bar: Hass", Film("Hass")) shouldBe true
    }
  }

  "A double bill one of whose works no database holds" should "be neither film, while a film billed with a talk stays that film" in {
    // PL Kino Pałacowe, 2026-10-05: "Akademia Polskiego Filmu: (Wyobrażone) początki polskiego kina | Historia kina w
    // Popielawach + Pruska kultura" took the 1998 "Historia kina w Popielawach": TMDB holds no "Pruska kultura" (a
    // 1908 short), so the bill's second work was never a candidate and nothing vetoed the first. User rule: neither.
    val films = Seq(F(157320, "Historia kina w Popielawach", 1998, "Jan Jakub Kolski", 98, 2),
      F(42199, "Bez znieczulenia", 1978, "Andrzej Wajda", 131, 3))
    // its page credits the first work's director and year; Kinematograf bills that film alone, by the same facts
    val bill  = listing(Rialto, "Akademia Polskiego Filmu: (Wyobrażone) początki polskiego kina | Historia kina w Popielawach + Pruska kultura",
      Some(1998), Some("Jan Jakub Kolski"))
    val alone = listing(KinoMikro, "Akademia Polskiego Filmu: „Historia kina w Popielawach”", Some(1998), Some("Jan Jakub Kolski"))
    val talks = Seq(alone, listing(Multikino, "Wajda. Bez znieczulenia + prelekcja"), listing(KinoApollo, "Bez znieczulenia + spotkanie z Andrzejem Wajdą"),
      listing(Helios, "Kino bez barier: Bez znieczulenia (AD + CC + PJM)"))
    val r = shipped(bill +: talks, films)
    withClue(rendered(r, (bill +: talks))) {
      r.decisionOf(bill.key).film shouldBe None
      talks.map(l => r.decisionOf(l.key).film) shouldBe Some(TmdbId(157320)) +: Seq.fill(3)(Some(TmdbId(42199)))
    }
    // a second work titled in numbers is a work too: Pałacowe's "… | Zakazane piosenki + 2 x 2 = 4"
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("Od nowa | Zakazane piosenki + 2 x 2 = 4")) shouldBe true
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("Bez znieczulenia + Q&A")) shouldBe false
    // Światowid: a poster tour is an event, not a second work
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("OPĘTANIE + TRASA PLAKATOWA")) shouldBe false
    // the programme a bill's last work runs into is the bill's, not that work's: Helios's "Basia. Humor w paski mam +
    // Kocia Szajka - Festiwal TAURON Młode Horyzonty. Seanse HDD" bills two films (review page: matches neither)
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("Basia. Humor w paski mam + Kocia Szajka - Festiwal TAURON Młode Horyzonty. Seanse HDD")) shouldBe true
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("11. UFF - Gala otwarcia + Demony")) shouldBe false
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("Pasażerka - premiera książki, pokaz filmu + dyskusja")) shouldBe false
    MultiFilmBill.billsTwoWholeWorks(MeasuredListing("Punku + spotkanie z reżyserem - Kino Kultura")) shouldBe false
    // a Q&A named with its guest, an introduction, a party, a drink or a choir beside one film is no second work (review
    // page 10-14..18, each judged right as the one film: Electric Palace Hastings, MAC Birmingham, Riverside, BEAM)
    Seq("Dead Souls + Alex Cox Q&A", "Charlie Shaw's Revenge + Director's Q&A", "The Weight + Recorded Ethan Hawke Introduction",
      "Classroom Cinema: The Staffroom (2021) + Introduction", "Christmas 2026: The Polar Express + Pyjama Party",
      "13 Going on 30 + FREE Mocktail", "50 Years of Punk + Director's Q&A + Hastings Punk Choir")
      .foreach(title => withClue(title)(MultiFilmBill.billsTwoWholeWorks(MeasuredListing(title)) shouldBe false))
    // an unspaced "+" between two works of two words or more joins them too: UK Odeon's "We're Going on a Bear
    // Hunt+Tiger Who Came to..." ×81 took Bear Hunt (convergence 2026-10-14); a "+" inside one title stays its own
    // ("Love+War", "Orwell: 2+2=5"), and so does one joining a word to a talk or a format ("Q+A", "RB+O 2026/27")
    val unspaced = MeasuredListing("We're Going on a Bear Hunt+Tiger Who Came to...")
    thePoint {
      MultiFilmBill.billsTwoWholeWorks(unspaced) shouldBe true
      MultiFilmBill.billsTwoWorks(unspaced) shouldBe true
      Seq("Love+War", "Orwell: 2+2=5", "Panem-Mockingjay 1+2", "Carmen (RB+O 2026/27)", "Film+Gespräch: Elser",
        "London, From The Margins: Brick by Brick (Grime) Screening & Q+A Panel Talk", "Rocky  (Best of Cinema+Lichtperlen)")
        .foreach(title => withClue(title)(MultiFilmBill.billsTwoWorks(MeasuredListing(title)) shouldBe false))
    }
  }

  "A listing billing several films by a word that says so" should "be none of them, while a film whose own title carries the word stays that film" in {
    // prod, 2026-10-06: US Frida Cinema's "Triple Feature: Lord of the Rings" (all three films back to back) took "The
    // Return of the King" pooled at 61.2%; UK Showcase's "The Dark Knight Trilogy" {Christopher Nolan} took "The Dark
    // Knight" beside its bare listings; PL "Maraton Horrorów" (three horrors, none of them "Whistle") took "Whistle", a
    // venue having filed the film under the marathon's name.
    val films = Seq(F(122, "The Lord of the Rings: The Return of the King", 2003, "Peter Jackson", 201, 48),
      F(120, "The Lord of the Rings: The Fellowship of the Ring", 2001, "Peter Jackson", 179, 40),
      F(155, "The Dark Knight", 2008, "Christopher Nolan", 152, 48),
      F(1193501, "Whistle", 2026, "Corin Hardy", 100, 12, alternatives = Seq("Maraton horrorów")),
      F(10518, "Marathon Man", 1976, "John Schlesinger", 125, 15), F(27318, "Trilogy of Terror", 1975, "Dan Curtis", 72, 8))
    val bills = Seq(listing(Rialto, "Triple Feature: Lord of the Rings", director = Some("Peter Jackson")),
      listing(Multikino, "The Dark Knight Trilogy", director = Some("Christopher Nolan")), listing(KinoMikro, "Maraton Horrorów"))
    val dark  = Seq(KinoApollo, Helios).map(listing(_, "The Dark Knight", Some(2008), Some("Christopher Nolan"), Some(152)))
    val whistle = listing(KinoMuza, "Maraton horrorów", Some(2026), Some("Corin Hardy"))
    val own   = Seq(listing(Kinoteka, "Marathon Man", Some(1976)), listing(KinoOaza, "Trilogy of Terror", Some(1975)))
    val all   = bills ++ dark ++ own
    val r = shipped(all, films)
    withClue(rendered(r, all)) {
      bills.map(l => r.decisionOf(l.key).film) shouldBe Seq(None, None, None)
      dark.map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(155)), Some(TmdbId(155)))
      own.map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(10518)), Some(TmdbId(27318)))
    }
    // a venue billing the film under the marathon's name, crediting its director, still bills a marathon: none
    val withFilm = shipped(Seq(bills(2), whistle), films)
    thePoint {
      withClue(withFilm.decisionOf(whistle.key).render)(Seq(bills(2), whistle).map(l => withFilm.decisionOf(l.key).film) shouldBe Seq(None, None))
    }
  }

  "A programme of shorts" should "be no feature it is named like, nor are its siblings billing it under its banner" in {
    // DE recording 38355584482: Kino Central Berlin's and Moviemento's "Pornfilmfestival: The more the merrier" took
    // Stevens' 1943 "The More the Merrier" (favoured-calibrated, 39.1%); their sibling "Pornfilmfestival Warm Up: The
    // more the merrier - shortfilms presented by Paulita Pappel" says what it is, a block of shorts
    val films   = Seq(F(80616, "The More the Merrier", 1943, "George Stevens", 104, 10), F(155, "The Dark Knight", 2008, "Christopher Nolan", 152, 48))
    val shorts  = listing(Rialto, "Pornfilmfestival Warm Up: The more the merrier - shortfilms presented by Paulita Pappel")
    val banners = Seq(KinoApollo, Helios).map(listing(_, "Pornfilmfestival: The more the merrier"))
    val bare    = listing(Multikino, "The More the Merrier", Some(1943), Some("George Stevens"))
    val all     = shorts +: banners :+ bare
    val r = shipped(all, films)
    withClue(rendered(r, all)) {
      (shorts +: banners).map(l => r.decisionOf(l.key).film) shouldBe Seq(None, None, None)
      // the film billed by its own title alone, as the venue credits it, stays the film
      r.decisionOf(bare.key).film shouldBe Some(TmdbId(80616))
    }
    // and a franchise's bare listings beside a bill of it stay their film: "The Dark Knight" carries no banner of the bill's
    val dark = Seq(KinoApollo, Helios).map(listing(_, "The Dark Knight", Some(2008), Some("Christopher Nolan"), Some(152)))
    val trilogy = shipped(listing(Multikino, "The Dark Knight Trilogy", director = Some("Christopher Nolan")) +: dark, films)
    thePoint {
      dark.map(l => trilogy.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(155)), Some(TmdbId(155)))
    }
  }

  "A marathon billing one title after a dash" should "be that title's film when no other film's title extends it, and none of a franchise's" in {
    // the review page, 2026-10-06: PL "Inna Mamusia - maraton" is Inna mamusia (2026), a film no sequel extends; the
    // corpus's "Piraci z Karaibów - maraton" and "Władca Pierścieni - maraton (wersja reżyserska)" bill a franchise's
    // films — no film is titled "Piraci z Karaibów" alone, and Bakshi's 1978 "Władca Pierścieni" is extended by
    // Jackson's three
    val films = Seq(F(1400837, "Inna mamusia", 2026, "Kristoffer Rus", 92, 6),
      F(22, "Piraci z Karaibów: Klątwa Czarnej Perły", 2003, "Gore Verbinski", 143, 30),
      F(58, "Piraci z Karaibów: Skrzynia umarlaka", 2006, "Gore Verbinski", 151, 25),
      F(123, "Władca Pierścieni", 1978, "Ralph Bakshi", 132, 8),
      F(120, "Władca Pierścieni: Drużyna Pierścienia", 2001, "Peter Jackson", 179, 40))
    val one = listing(KinoMuza, "Inna Mamusia - maraton")
    val franchises = Seq(listing(Kinoteka, "Piraci z Karaibów - maraton"), listing(KinoOaza, "Władca Pierścieni - maraton (wersja reżyserska)"))
    val r = shipped(one +: franchises, films)
    withClue((one +: franchises).map(l => r.decisionOf(l.key).render).mkString("\n")) {
      r.decisionOf(one.key).film shouldBe Some(TmdbId(1400837))
      franchises.map(l => r.decisionOf(l.key).film) shouldBe Seq(None, None)
    }
    // a marathon heading the title bills several whatever follows ("Maraton Horrorów"), as does one beside a "+"
    MultiFilmBill.billedOne(Seq("Maraton Horrorów")) shouldBe None
    MultiFilmBill.billedOne(Seq("Shrek + Shrek 2 - maraton")) shouldBe None
    MultiFilmBill.billedOne(Seq("Inna Mamusia - maraton")) shouldBe Some("Inna Mamusia")
    // a trilogy is never one film: DE JAC Kino Attendorn's "DUNE - Trilogie" took Lynch's Dune (1984) as the title it annotated
    MultiFilmBill.billedOne(Seq("DUNE - Trilogie")) shouldBe None
    MultiFilmBill.marker(Seq("DUNE - Trilogie")) shouldBe Some("trilogie")
  }

  "A double bill sharing its first work's search form" should "not join that work's bare listing when its second work is another listing's" in {
    // UK, 2026-10-01: "Toddler Club: Tabby McTat + Room on the Broom" {Various Directors} searches as "Tabby McTat";
    // joined to the bare "Tabby McTat" ×23, its directors vetoed the film for all of them. A bill whose second
    // part is a talk ("Wajda. Bez znieczulenia + prelekcja") still joins the film's own listings.
    val films = Seq(F(1205520, "Tabby McTat", 2024, "Jac Hamman", 27, 2), F(82390, "Room on the Broom", 2012, "Jan Lachauer", 27, 6),
      F(42199, "Bez znieczulenia", 1978, "Andrzej Wajda", 131, 3))
    val tabby = Seq(listing(Rialto, "Tabby McTat"), listing(KinoApollo, "Tabby McTat"))
    val bill  = listing(Multikino, "Toddler Club: Tabby McTat + Room on the Broom", director = Some("Various Directors"))
    val broom = listing(Rialto, "Room on the Broom")
    val wajda = Seq(listing(Rialto, "Bez znieczulenia", director = Some("Andrzej Wajda")), listing(KinoApollo, "Bez znieczulenia"),
      listing(Multikino, "Wajda. Bez znieczulenia + prelekcja"))
    val all = tabby ++ Seq(bill, broom) ++ wajda
    val r = shipped(all, films)
    withClue(rendered(r, all)) {
      tabby.map(l => r.decisionOf(l.key).film) shouldBe Seq(Some(TmdbId(1205520)), Some(TmdbId(1205520)))
      wajda.map(l => r.decisionOf(l.key).film) shouldBe Seq.fill(3)(Some(TmdbId(42199)))
    }
  }

  "The pooled vote" should "not take the film TMDB's ranking favours when the cluster's own facts favour another" in {
    // PL, "Camino dla opornych" at four venues: one publishes the original title "Santiago" and
    // 113 minutes, one only the runtime, two nothing. "Santiago" returns Gordon Douglas's 93-minute
    // 1956 film first and a 113-minute "Santiago!" fourth. Pooled, every fact the cluster publishes
    // fits the fourth better; only the ranking carried the first past the cut.
    val films = Seq(F(197704, "Santiago", 1956, "Gordon Douglas", 93, 3), F(801, "Santiago Calatrava", 2001, "A", 50, 2.8),
      F(802, "Santiago Bernabéu", 2010, "B", 45, 2.5), F(373623, "Santiago!", 1970, "Someone", 113, 1))
    val credited = listing(Helios, "Camino dla opornych - KNT", runtime = Some(113)).copy(originalTitle = Some("Santiago"))
    val timed    = listing(KinoApollo, "Camino dla opornych | CHKF", runtime = Some(113))
    val bare     = Seq(Multikino, Rialto).map(listing(_, "Camino dla opornych"))
    val r = shipped(credited +: timed +: bare, films)
    (credited +: timed +: bare).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(197704)))
  }

  "A title piece naming the listing's own venue" should "not name a film, whatever TMDB's ranking says" in {
    // PL, Kino Twierdza bills its screenings "TWIERDZA - VINCENT. LEGENDA OCEANU": the venue's
    // name is a segment, and "Twierdza" is The Rock's Polish title. US, the Alamo Drafthouse
    // circuit's "Dismember the Alamo 2026 - Chicago" at its Chicago venue names the city, not the
    // musical. With nothing else to go on, the ranking must not pick either.
    val rock    = Seq(F(9802, "Twierdza", 1996, "Michael Bay", 137, 10), F(26198, "Twierdza", 1983, "Michael Mann", 96, 4))
    val billed  = listing(models.KinoTwierdza, "TWIERDZA - VINCENT. LEGENDA OCEANU")
    val bd      = shipped(Seq(billed), rock).decisionOf(billed.key)
    withClue(bd.render)(bd.film shouldBe None)
    val chicago = Seq(F(1574, "Chicago", 2002, "Rob Marshall", 113, 6), F(128298, "Chicago", 1927, "Frank Urson", 103, 1))
    val venue   = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.labels.nominative == "Chicago")).get
    val circuit = listing(venue, "Dismember the Alamo 2026 - Chicago")
    val cd      = shipped(Seq(circuit), chicago).decisionOf(circuit.key)
    thePoint {
      withClue(cd.render)(cd.film shouldBe None)
    }
  }

  it should "still name the film elsewhere, and as the whole title at the venue itself" in {
    val chicago = Seq(F(1574, "Chicago", 2002, "Rob Marshall", 113, 6), F(128298, "Chicago", 1927, "Frank Urson", 103, 1))
    val here    = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.labels.nominative == "Chicago")).get
    val banner  = listing(KinoMuza, "Dismember the Alamo 2026 - Chicago")
    val whole   = listing(here, "Chicago")
    shipped(Seq(banner), chicago).decisionOf(banner.key).film shouldBe Some(TmdbId(1574))
    shipped(Seq(whole), chicago).decisionOf(whole.key).film shouldBe Some(TmdbId(1574))
    // US, "Charlotte (2021)" at a Charlotte venue: the city and a year are the whole title.
    val charlotte = Seq(F(844135, "Charlotte", 2021, "Tahir Rana", 92, 6), F(2, "Charlotte", 1974, "Someone Else", 90, 1))
    val there     = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.labels.nominative == "Charlotte")).get
    val dated     = listing(there, "Charlotte (2021)")
    thePoint {
      withClue(shipped(Seq(dated), charlotte).decisionOf(dated.key).render)(shipped(Seq(dated), charlotte).decisionOf(dated.key).film shouldBe Some(TmdbId(844135)))
    }
  }

  "A single letter a title's split leaves" should "find no film; a title of one letter alone still names its own" in {
    // PL Kino Wisła's "24. Festiwal TERRA - NOWA ZELANDIA - W POSZUKIWANIU KIWI" took Oliver Stone's "W." (2008) on day one
    // of the recording behind Verify scrape recording #96: the case split cut the preposition "W" off, and TMDB ranks "W."
    // first for it
    val stone = F(10523, "W.", 2008, "Oliver Stone", 129, 12)
    val terra = listing(models.KinoWisla, "24. Festiwal TERRA - Nowa zelandia - w poszukiwaniu kiwi")
      .copy(rawTitle = "24. Festiwal TERRA - NOWA ZELANDIA - W POSZUKIWANIU KIWI")
    val d = shipped(Seq(terra), Seq(stone)).decisionOf(terra.key)
    withClue(d.render)(d.film shouldBe None)
    // a film whose title is one letter, billed by it alone, is still its film: DE Schlosstheater Münster's "M", PL KinoPort's "X"
    val lang = F(832, "M", 1931, "Fritz Lang", 117, 15)
    val west = F(760104, "X", 2022, "Ti West", 105, 40)
    thePoint {
      Seq(listing(KinoMuza, "M") -> lang, listing(KinoMuza, "M (1931)") -> lang, listing(KinoMuza, "X") -> west,
          listing(KinoMuza, "W.", Some(2008)) -> stone).foreach { case (l, film) =>
        val own = shipped(Seq(l), Seq(lang, west, stone)).decisionOf(l.key)
        withClue(own.render)(own.film shouldBe Some(film.tmdb))
      }
    }
  }

  "A one-letter word heading a billing's words in capitals" should "stay with them, so no piece cut after it names a film" in {
    // PL Kino Wisła's "24. Festiwal TERRA - NOWA ZELANDIA - W POSZUKIWANIU KIWI" and "Misiowe Poranki: W KRAINIE DZIADKA DO
    // ORZECHÓW": the case split read the preposition "W" as no word in capitals and cut the run after it, searching
    // "POSZUKIWANIU KIWI" and "KRAINIE DZIADKA DO ORZECHÓW" — pieces no title of the billing is, each naming a film whose
    // title is those words whole
    val kiwi  = F(990001, "Poszukiwaniu kiwi", 2019, "Jan Nowak", 90, 20)
    val kraina = F(990002, "Krainie dziadka do orzechów", 2018, "Anna Kowalska", 80, 20)
    val terra = listing(models.KinoWisla, "24. Festiwal TERRA - Nowa zelandia - w poszukiwaniu kiwi")
      .copy(rawTitle = "24. Festiwal TERRA - NOWA ZELANDIA - W POSZUKIWANIU KIWI")
    val misie = listing(models.KinoWisla, "Misiowe Poranki: W krainie dziadka do orzechów")
      .copy(rawTitle = "Misiowe Poranki: W KRAINIE DZIADKA DO ORZECHÓW")
    Seq(terra, misie).foreach { l =>
      val d = shipped(Seq(l), Seq(kiwi, kraina)).decisionOf(l.key)
      withClue(d.render)(d.film shouldBe None)
    }
  }

  "A capitalised tag a venue bills beside many different titles" should "not name a film, whatever TMDB's ranking says" in {
    // PL Kino Amondo bills the Ukrainian Film Festival's screenings "Alim | UFF", "Atlantyda | UFF", "Odblask | UFF": the
    // festival's tag is a whole pipe-delimited piece, and "Uff" (2020) is an Indian film's title — TMDB's first hit for
    // it, while the real films' own searches return several. The tag recurs beside three different titles, never alone.
    val films = Seq(F(850957, "Uff", 2020, "Gehana Vasisth", 100, 12),
      F(618245, "Atlantis", 2019, "Valentyn Vasyanovych", 106, 3, alternatives = Seq("Atlantyda")),
      F(9701, "Atlantyda. Zaginiony ląd", 2001, "Gary Trousdale", 95, 30),
      F(869621, "Reflection", 2021, "Valentyn Vasyanovych", 125, 2, alternatives = Seq("Odblask")),
      F(9702, "Odblask księżyca", 1999, "Someone Else", 90, 20),
      F(1048075, "Alim", 1926, "Heorhiy Tasin", 80, 1), F(9703, "Alim i jego osioł", 2010, "Another One", 88, 15))
    val tagged = Seq("Alim | UFF", "Atlantyda | UFF", "Odblask | UFF").map(listing(models.KinoAmondo, _))
    val r = shipped(tagged, films)
    tagged.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(850957)))
    // the work beside the tag is searched by its own piece already: what TMDB answers "Odblask", "Atlantyda" and "Alim"
    // with is what the festival's films can be found by — the tag's own search ("UFF") only adds the namesake it denies
    Seq("Alim", "Atlantyda", "Odblask").zip(tagged).foreach { case (work, l) =>
      IdentityMeasures.searchQueries(Evidence.of(l, None).measured) should contain (work)
    }
  }

  "A festival's programme slot" should "name no film, whatever film carries the slot's name" in {
    // UK Everyman Screen on the Green Islington bills "Unrestricted View Horror Film Festival 2026: Opening Night" — the
    // festival's opening night, an event; the recording pooled it to the 2016 "Opening Night" (38.9%), prod weighed it at
    // 28.9%. The slot names Cassavetes' 1977 film as well: neither is the listing's.
    val films = Seq(F(311764, "Opening Night", 2016, "Isaac Rentz", 85, 12), F(33665, "Opening Night", 1977, "John Cassavetes", 144, 10))
    val slot  = listing(models.UkRoster("EverymanCinemaIslington"), "Unrestricted View Horror Film Festival 2026: Opening Night")
    val bare  = listing(models.UkRoster("EverymanCinemaIslington"), "Opening Night", Some(1977), Some("John Cassavetes"))
    val table = new FilmTable(films, normalizer)
    def denied(l: Listing) = NodeCandidates.of(Seq(l), table, normalizer, ResolveInputs.Unpinned)(_ => true)
      .flatMap(_.candidates).filter(_.denied).map(_.tmdbId).toSet
    denied(slot) shouldBe Set(TmdbId(311764), TmdbId(33665))
    withClue(shipped(Seq(slot), films).decisionOf(slot.key).render)(shipped(Seq(slot), films).decisionOf(slot.key).film shouldBe None)
    // the film itself, billed by its own title, is still the film
    denied(bare) should not contain 33665
  }

  "A billing as a silent film" should "take no film of the sound era, however its title names one" in {
    // DE Union Filmtheater Friedrichshagen "STUMMFILM MIT TOBIAS RANK:CHARLIE CHAPLIN" (2026-10-13 suspect audit): a silent
    // Chaplin programme with live music took the 1999 Indian film "Charlie Chaplin", its search's first hit
    val sound  = F(1152327, "Charlie Chaplin", 1999, "Someone Else", 140, 2)
    val silent = listing(models.KinoMuza, "STUMMFILM MIT TOBIAS RANK:CHARLIE CHAPLIN")
    withClue(shipped(Seq(silent), Seq(sound)).decisionOf(silent.key).render)(shipped(Seq(silent), Seq(sound)).decisionOf(silent.key).film shouldBe None)
    // a silent-era film it names is still its film
    val nosferatu = F(653, "Nosferatu", 1922, "F.W. Murnau", 94, 10)
    val murnau    = listing(models.KinoMuza, "STUMMFILM MIT TOBIAS RANK:NOSFERATU", Some(1922), Some("F.W. Murnau"))
    thePoint {
      withClue(shipped(Seq(murnau), Seq(nosferatu)).decisionOf(murnau.key).render)(shipped(Seq(murnau), Seq(nosferatu)).decisionOf(murnau.key).film shouldBe Some(TmdbId(653)))
    }
  }

  "A billing crediting its work to an author" should "take no older namesake its author did not direct" in {
    // DE Cineplex ×5 "Fallen Angels by Noël Coward" (prod 2026-10-19): the 2026 capture of Coward's play, which prod took
    // as Wong Kar-wai's 1995 "Fallen Angels" by its runtime and popularity; "by Noël Coward" credits the play's author
    val october  = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 10, 22)))
    val wong     = F(11220, "Gefallene Engel", 1995, "Wong Kar-wai", 99, 30, original = Some("Fallen Angels"), alternatives = Seq("Fallen Angels"))
    val capture  = F(1702350, "Fallen Angels", 2026, "Scott Ellis", 97, 1)
    val coward   = listing(models.KinoMuza, "Fallen Angels by Noël Coward", runtime = Some(97)).copy(originalTitle = Some("Fallen Angels"), screenings = october)
    def took(l: Listing, films: Seq[F]) = { val d = shipped(Seq(l), films).decisionOf(l.key); withClue(d.render)(d.film) }
    took(coward, Seq(wong)) shouldBe None
    // beside the capture's record the namesake still outranks it on the billing's own facts: no film, never the namesake
    took(coward, Seq(wong, capture)) should not contain 11220
    // the author's own film, the credit inside the film's own title, an author named by a lone surname, a host or a
    // score credited beside the film, a namesake of the season itself: none is ruled out
    def recordOf(film: F) = new FilmTable(Seq(film), normalizer).film(TmdbId(film.id)) match {
      case Answer.Known(Some(record)) => record
      case other                      => fail(s"no record of ${film.id}: $other")
    }
    def deniesIt(title: String, film: F, season: Int = 2026) = BillingParse(title).author.exists(credit =>
      ListingShape.creditDenies(credit, recordOf(film), Some(season)))
    thePoint {
      deniesIt("Fallen Angels by Noël Coward", wong) shouldBe true
      deniesIt("Fallen Angels By Noël Coward (OV)", wong) shouldBe true
      deniesIt("Fallen Angels by Noël Coward", wong, season = 1996) shouldBe false
      deniesIt("Fallen Angels by Noël Coward", capture) shouldBe false
      deniesIt("Vertigo by Alfred Hitchcock", F(426, "Vertigo", 1958, "Alfred Hitchcock", 128, 20)) shouldBe false
      deniesIt("Vertigo by Hitchcock", F(426, "Vertigo", 1958, "Somebody Else", 128, 20)) shouldBe false
      deniesIt("Lawrence von Arabien", F(947, "Lawrence", 1962, "David Lean", 216, 20)) shouldBe false
      deniesIt("Der Graf von Monte Cristo", F(11362, "Der Graf", 2002, "Kevin Reynolds", 131, 20)) shouldBe true
      deniesIt("Mary Shelley's Frankenstein by Mary Shelley", F(3036, "Mary Shelley's Frankenstein", 1994, "Kenneth Branagh", 123, 15)) shouldBe false
      deniesIt("Blow-Up + Intro by Mik Wilkojc", F(1052, "Blow-Up", 1966, "Michelangelo Antonioni", 111, 15)) shouldBe false
      deniesIt("Nosferatu (1922) with Live Score by Hugo Max", F(653, "Nosferatu", 1922, "F.W. Murnau", 94, 10)) shouldBe false
      deniesIt("Sexy Beast - Presented by Jackie Treehorn", F(11826, "Sexy Beast", 2000, "Jonathan Glazer", 89, 10)) shouldBe false
      BillingParse("Stand by Me").author shouldBe None
    }
  }

  "A listing the identity model takes up lean (prod's archive read, its showtimes left on the server)" should
    "keep the season it screens in, and be decided as when read whole" in {
    // prod 2026-10-21 (image 96fb23c): the take-up read no showtime of a film billing no stage work, so every rule reading
    // the season (a festival's catalogue namesake, an author's credit, a namesake only streamed in the country) never
    // fired there — DE Pornfilmfestival's "The more the merrier" kept Stevens' 1943 comedy, UK The Poly's "A Christmas Carol
    // by Patrick Barlow" Zemeckis's 2009 film, while every recording, read whole, cured them
    def read(title: String, lean: Boolean) = {
      val whole = models.CinemaMovie(models.Movie(title), KinoMuza, None, None, None, Nil, Nil,
        Seq(models.Showtime(java.time.LocalDateTime.of(2026, 10, 22, 20, 0), None), models.Showtime(java.time.LocalDateTime.of(2026, 10, 24, 18, 0), None)))
      Listing.of(KinoMuza, if lean then models.LeanListing.leanFilm(whole, LeanStageWorks.billsStageWork) else whole, normalizer)
    }
    val merrier = F(80616, "The More the Merrier", 1943, "George Stevens", 104, 10)
    val carol   = F(17979, "A Christmas Carol", 2009, "Robert Zemeckis", 96, 30)
    for (title, film) <- Seq("Pornfilmfestival: The more the merrier" -> merrier, "A Christmas Carol by Patrick Barlow" -> carol) do {
      val lean = read(title, lean = true)
      lean.screenings.season shouldBe Some(2026)
      lean.screenings.days shouldBe Nil
      lean.screenings shouldBe read(title, lean = true).screenings
      val d = shipped(Seq(lean), Seq(film)).decisionOf(lean.key)
      withClue(d.render)(d.film shouldBe None)
      shipped(Seq(read(title, lean = false)), Seq(film)).decisionOf(lean.key).film shouldBe None
    }
    // a day passing moves no lean listing: its season is all it holds of its days
    ScreeningDays.ofSeason(java.time.LocalDate.of(2026, 10, 22)) shouldBe ScreeningDays.ofSeason(java.time.LocalDate.of(2027, 3, 1))
    ScreeningDays.ofSeason(java.time.LocalDate.of(2026, 10, 22)) should not be ScreeningDays.ofSeason(java.time.LocalDate.of(2027, 7, 1))
  }

  "A film festival billed by its own name" should "name no film, not even one whose alternative title it is, nor one a feed links" in {
    // DE "Alpen Film Festival 2026" at nine venues (2026-10-13 suspect audit): the festival's programme; Cineamo linked
    // it to the 13-minute short "How I Started A Film Festival", whose TMDB record carries the billing as an alternative
    // title, and prod took it at 100%. "Free Ride Filmfestival" took a 52-minute documentary its search ranked first.
    val short  = F(1625266, "How I Started A Film Festival", 2026, "Nico Cariati", 13, 1, alternatives = Seq("Alpen Film Festival 2026"))
    val doc    = F(1686112, "IA, au cœur du cinéma", 2026, "Someone Else", 52, 2, alternatives = Seq("Free Ride Filmfestival"))
    val alpen  = Seq(models.KinoMuza, models.Helios, models.Multikino).map(v =>
      fed(listing(v, "Alpen Film Festival 2026"), "cineamo", "1625266m").copy(originalTitle = Some("How I Started A Film Festival")))
    val ride   = listing(models.KinoApollo, "Free Ride Filmfestival")
    val r      = shipped(alpen :+ ride, Seq(short, doc))
    (alpen :+ ride).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe None))
    // the short billed by its own title is still the short
    val own = listing(models.KinoMuza, "How I Started A Film Festival", Some(2026), Some("Nico Cariati"))
    thePoint {
      withClue(shipped(Seq(own), Seq(short)).decisionOf(own.key).render)(shipped(Seq(own), Seq(short)).decisionOf(own.key).film shouldBe Some(TmdbId(1625266)))
    }
  }

  "A capitalised tag a venue bills beside many different titles" should "still name the film billed whole, or beside a tag the venues bill around many films" in {
    // a piece in capitals billed ONCE is a title piece like any other ("MAX | Pokaz specjalny" is Max), and a work in
    // capitals billed under banners that recur themselves is the work ("UFF | Kino Seniora" beside "Lalka | Kino
    // Seniora", "Vinci | Kino Seniora", …)
    val max    = listing(models.KinoAmondo, "MAX | Pokaz specjalny")
    val d      = shipped(Seq(max), Seq(F(9801, "Max", 2002, "Menno Meyjes", 108, 12))).decisionOf(max.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(9801)))
    val films  = Seq(F(850957, "Uff", 2020, "Gehana Vasisth", 100, 12))
    val banners = Seq("Kino Seniora", "Klub Filmowy", "Tani Wtorek")
    val others  = banners.flatMap(b => Seq("Lalka", "Vinci", "Chłopi").map(t => listing(models.KinoMuza, s"$t | $b")))
    val worked  = banners.map(b => listing(models.KinoAmondo, s"UFF | $b"))
    val r = shipped(others ++ worked, films)
    thePoint {
      worked.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(850957))))
    }
  }

  "A title naming two films by disjoint pieces" should "take neither on the title alone, nor its plain piece's film" in {
    // PL, Blackhurst's horror "Dolly" is distributed as "Lalka", as Kawalski's "Lalka" is.
    // "Lalka (Dolly)" names Kawalski's film by one word and Blackhurst's by the other; it publishes
    // nothing else, so neither its own score nor the "Lalka" segment's must-link to Kawalski's
    // credited listings may decide between them.
    val films    = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 162, 3), F(1309083, "Dolly", 2026, "Rod Blackhurst", 83, 10),
      F(81315, "Lalka", 1968, "Wojciech Has", 152, 2.5))
    val credited = lalkaCredited
    val horror   = listing(Rialto, "Lalka (ale to horror)", Some(2025), Some("Rod Blackhurst"), Some(82))
    val both     = listing(KinoMuza, "Lalka (Dolly)")
    val r = shipped(credited ++ Seq(horror, both), films)
    withClue(rendered(r, (credited ++ Seq(horror, both)))) {
      credited.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(1321666)))
      r.decisionOf(horror.key).film shouldBe Some(TmdbId(1309083))
      r.decisionOf(both.key).film should not be Some(1321666)
    }
    r.violations shouldBe 0
  }

  it should "take the gloss's horror when the listing credits nobody but its facts are the horror's" in {
    // PL, Cinema City's "Lalka (ale to horror)" ("Lalka (but it's the horror)"): 2025, 82 minutes,
    // no director. Only its year and runtime tell Blackhurst's 83-minute "Dolly" from Kawalski's
    // 162-minute "Lalka" credited everywhere else.
    val films    = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 162, 3), F(1309083, "Dolly", 2026, "Rod Blackhurst", 83, 10,
      alternatives = Seq("Lalka")), F(81315, "Lalka", 1968, "Wojciech Has", 152, 2.5))
    val credited = lalkaCredited
    val horror   = Seq(CinemaCityPoznanPlaza, CinemaCityKinepolis, CinemaCityWroclavia).map(listing(_, "Lalka (ale to horror)", Some(2025), None, Some(82)))
    val r = shipped(credited ++ horror, films)
    withClue(rendered(r, (credited ++ horror))) {
      credited.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(1321666)))
      horror.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(1309083)))
    }
  }

  it should "take neither for a programme whose two films' titles share words but not their place in it" in {
    // UK, Odeon's "The Gruffalo + The Gruffalo's Child" (×39): 53 minutes, both films' directors
    // credited. Its title starts with one film's title and ends with the other's; the two share
    // "The Gruffalo", so read as word sets they looked nested and the pooled vote took one film.
    // They sit at spans of the title that do not overlap: the title names both alike, its facts fit
    // both alike (both directors, the runtime of neither), so it takes neither.
    val films    = Seq(F(28118, "The Gruffalo", 2009, "Max Lang", 27, 8), F(81684, "The Gruffalo's Child", 2011, "Johannes Weiland", 27, 6))
    val plain    = Seq(Multikino, Helios).map(listing(_, "The Gruffalo", director = Some("Max Lang"), runtime = Some(27)))
    val bill     = Seq(KinoApollo, Rialto).map(listing(_, "The Gruffalo + The Gruffalo's Child",
      director = Some("Jakob Schuh, Max Lang, Johannes Weiland"), runtime = Some(53)))
    val r = shipped(plain ++ bill, films)
    withClue(rendered(r, (plain ++ bill))) {
      plain.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(28118)))
      bill.foreach(l => r.decisionOf(l.key).film shouldBe None)
    }
    r.violations shouldBe 0
  }

  it should "take neither film though the facts of such a title fit one" in {
    // The same title credited to one film's director at its runtime: still a double programme, so neither film (user rule).
    val films = Seq(F(28118, "The Gruffalo", 2009, "Max Lang", 27, 8), F(81684, "The Gruffalo's Child", 2011, "Johannes Weiland", 27, 6))
    val one   = listing(KinoApollo, "The Gruffalo + The Gruffalo's Child", Some(2011), Some("Johannes Weiland"), Some(27))
    val d = shipped(Seq(one), films).decisionOf(one.key)
    withClue(d.render)(d.film shouldBe None)
  }

  it should "still take a film whose own title joins two others' ('Romeo + Juliet', 'Fast & Furious')" in {
    val romeo  = Seq(F(454, "Romeo + Juliet", 1996, "Baz Luhrmann", 120, 30), F(6003, "Romeo", 2011, "Someone Else", 90, 2),
      F(6004, "Juliet", 2015, "Another One", 95, 2), F(6005, "Romeo and Juliet", 1968, "Franco Zeffirelli", 138, 15))
    val furious = Seq(F(13804, "Fast & Furious", 2009, "Justin Lin", 107, 40), F(6006, "Fast", 2010, "Someone Else", 80, 2),
      F(6007, "Furious", 2017, "Another One", 110, 3))
    val bareRomeo   = listing(KinoApollo, "Romeo + Juliet")
    val bareFurious = listing(KinoApollo, "Fast & Furious")
    withClue(shipped(Seq(bareRomeo), romeo).decisionOf(bareRomeo.key).render)(shipped(Seq(bareRomeo), romeo).decisionOf(bareRomeo.key).film shouldBe Some(TmdbId(454)))
    withClue(shipped(Seq(bareFurious), furious).decisionOf(bareFurious.key).render)(
      shipped(Seq(bareFurious), furious).decisionOf(bareFurious.key).film shouldBe Some(TmdbId(13804)))
  }

  it should "still join a decorated spelling whose other pieces name no film to its plain siblings" in {
    val films    = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 162, 3), F(81315, "Lalka", 1968, "Wojciech Has", 152, 2.5))
    val credited = Seq(Multikino, Helios).map(listing(_, "Lalka", Some(2026), Some("Maciej Kawalski"), Some(162)))
    val premiere = listing(KinoMuza, "Oficjalna premiera: Lalka")
    val r = shipped(credited :+ premiere, films)
    withClue(r.decisionOf(premiere.key).render)(r.decisionOf(premiere.key).film shouldBe Some(TmdbId(1321666)))
  }

  "A title a venue publishes beside a record's own title as its original" should
    "name that record wherever the title is listed" in {
    // PL, André Rieu's 2026 Maastricht concert: TMDB titles it in English only, so "Andre Rieu. Niech
    // żyje Maastricht!" relates to it by a few shared words (`overlap`, 5.1%). Multikino's detail
    // page publishes the English title as the original: the Polish title is that record's title in
    // Polish at Cinema City too, which credits the production company and the country the concert
    // is staged in (the Netherlands; TMDB's origin is Belgium): read by those shared words, its own
    // facts denied the record, and the bare listings, title-linked to both, followed neither.
    val films = Seq(F(1702801, "André Rieu's 2026 Summer Concert: Viva Maastricht!", 2026, "", 0, 0.5, countries = Seq("BE")))
    val multikino = Seq(Multikino, Helios).map(listing(_, "Andre Rieu. Niech żyje Maastricht!", runtime = Some(185))
      .copy(originalTitle = Some("Andre Rieu's 2026 Summer Concert: Viva Maastricht!")))
    val cinemaCity = listing(KinoApollo, "Andre Rieu. Niech żyje Maastricht!", Some(2026), Some("André Rieu Productions"), Some(185))
      .copy(countries = Seq("Holandia"))
    val bare       = Seq(KinoMuza, Rialto).map(listing(_, "André Rieu. Niech żyje Maastricht!"))
    val all = multikino ++ Seq(cinemaCity) ++ bare
    val r = shipped(all, films)
    withClue(rendered(r, all)) {
      all.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(1702801)))
    }
    r.violations shouldBe 0
  }

  "A listing whose title and credited director name one film" should "not take another film of that director its title does not name" in {
    // US, Syndicated's "Zodiac", credited to David Fincher at 139 minutes — Fight Club's runtime,
    // not Zodiac's 157. The walk of Fincher's filmography reached Fight Club; the runtime fit made
    // it the best score, six same-titled namesakes weighing on Zodiac. The title and the director
    // name Zodiac together.
    val films  = Seq(F(1949, "Zodiac", 2007, "David Fincher", 157, 20), F(550, "Fight Club", 1999, "David Fincher", 139, 40)) ++
      (1 to 6).map(i => F(2000 + i, "Zodiac", 1970 + 5 * i, s"Director $i", 90, 1))
    val zodiac = listing(Rialto, "Zodiac", director = Some("David Fincher"), runtime = Some(139))
    val d = shipped(Seq(zodiac), films).decisionOf(zodiac.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(1949)))
  }

  it should "still take a walked film when its title names none of that director's films" in {
    // The Polish title of a documentary TMDB's search does not return: the walk is the only path.
    val films    = Seq(F(431444, "The Curious World of Hieronymus Bosch", 2016, "David Bickerstaff", 90, 8))
    val credited = listing(KinoMuza, "Osobliwy świat Hieronymusa Boscha", Some(2016), Some("David Bickerstaff"), Some(90))
    shipped(Seq(credited), films).decisionOf(credited.key).film shouldBe Some(TmdbId(431444))
  }

  "A film of the venue's own language" should "never be taken for a title sharing no word with any of its titles" in {
    // UK Picture House Uckfield (prod 2026-10-14, labelled wrong): "Gremlins Special Event" {Joe Dante} [120′] took
    // Innerspace on its director and running time, the title naming another Dante film; "Social Reckoning" {Aaron Sorkin}
    // [130′] took The Trial of the Chicago 7 the same way. An English-language film is billed in England by its title.
    val dante = Seq(F(2614, "Innerspace", 1987, "Joe Dante", 120, 20, countries = Seq("US")),
      F(927, "Gremlins", 1984, "Joe Dante", 106, 30, countries = Seq("US")))
    val gremlins = listing(UkRoster("PictureHouseUckfield"), "Gremlins Special Event", director = Some("Joe Dante"), runtime = Some(120))
    val d = shipped(Seq(gremlins), dante).decisionOf(gremlins.key)
    withClue(d.render)(d.film should not be Some(2614))
    val sorkin = Seq(F(556984, "The Trial of the Chicago 7", 2020, "Aaron Sorkin", 130, 20, countries = Seq("US")),
      F(517088, "Being the Ricardos", 2021, "Aaron Sorkin", 125, 15, countries = Seq("US")))
    val social = listing(UkRoster("PictureHouseUckfield"), "Social Reckoning", director = Some("Aaron Sorkin"), runtime = Some(130))
    val s = shipped(Seq(social), sorkin).decisionOf(social.key)
    withClue(s.render)(s.film shouldBe None)
    // a film of another language is billed by the venue's translation of its title, which TMDB may not carry (PL "Kupiłem
    // motocykl, który jest wampirem", the 1990 British film), and one whose title is run together in the billing ("NTLive:
    // Hayfever" of "National Theatre Live: Hay Fever") still shares its words
    val vampire = Seq(F(41153, "I Bought a Vampire Motorcycle", 1990, "Dirk Campbell", 105, 5, countries = Seq("GB", "US")))
    val translated = listing(KinoMuza, "Kupiłem motocykl, który jest wampirem", director = Some("Dirk Campbell"), runtime = Some(105))
    shipped(Seq(translated), vampire).decisionOf(translated.key).film shouldBe Some(TmdbId(41153))
    def record(title: String) = Film(title, countries = Some(Seq("GB")))
    thePoint {
      IdentityMeasures.sharesNoWord(MeasuredListing("NTLive: Hayfever"), record("National Theatre Live: Hay Fever")) shouldBe false
      IdentityMeasures.sharesNoWord(MeasuredListing("Social Reckoning"), record("The Trial of the Chicago 7")) shouldBe true
      // nor does one the billing misspells by a letter (DE "Grenzrerfahrungen - Bike Expeditionen ins Unbekannte")
      IdentityMeasures.sharesNoWord(MeasuredListing("Grenzrerfahrungen - Bike Expeditionen ins Unbekannte"), record("Grenzerfahrungen")) shouldBe false
    }
  }

  "A billing naming a film beside a stage company" should "take no film, though the piece names the venue's town" in {
    // UK The Forum Northallerton (prod 2026-10-14, labelled wrong): "SISTER ACT - NORTHALLERTON MUSICAL THEATRE COMPANY"
    // [150′], an amateur company's staging of the musical, joined the 1992 film's family by its "SISTER ACT" piece; the
    // piece beside it names the town, which read as the venue's own wording
    val films = Seq(F(2005, "Sister Act", 1992, "Emile Ardolino", 100, 30, countries = Seq("US")),
      F(6279, "Sister Act 2: Back in the Habit", 1993, "Bill Duke", 107, 20, countries = Seq("US")))
    val company = listing(UkRoster("TheForumNorthallerton"), "SISTER ACT - NORTHALLERTON MUSICAL THEATRE COMPANY", runtime = Some(150))
    val film = Seq(Multikino, Helios, KinoApollo, Rialto, KinoMikro).map(listing(_, "Sister Act", Some(1992), Some("Emile Ardolino"), Some(100)))
    val r = shipped(company +: film, films)
    withClue(r.decisionOf(company.key).render)(r.decisionOf(company.key).film shouldBe None)
    film.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(2005)))
    // a billing naming no staging is read as before: a widely screened film whose title is a talk's word ("Rozmowa", The
    // Conversation) at its farewell screening (the fixture corpus's Kino za Rogiem Cafe)
    val conversation = Seq(F(592, "Rozmowa", 1974, "Francis Ford Coppola", 113, 20, countries = Seq("US")))
    val farewell = listing(KinoMuza, "Rozmowa - pożegnanie z filmem")
    val plain = Seq(Multikino, Helios, KinoApollo, Rialto, KinoMikro, Kinoteka).map(listing(_, "Rozmowa", Some(1974), Some("Francis Ford Coppola"), Some(113)))
    val f = shipped(farewell +: plain, conversation).decisionOf(farewell.key)
    thePoint {
      withClue(f.render)(f.film shouldBe Some(TmdbId(592)))
    }
  }

  "A strand named with a stage word" should "take the plain film it bills, stating no fact of it" in {
    // The staging piece (138b55d52) outweighs every keep but a stated fact; a strand's banner — the leading piece a colon
    // closes — naming a stage word is the venue's programme, not a staging of the work: "Musical Monday: Grease" is the
    // 1978 film the other venues bill plainly, and "Stage & Screen: Wicked: For Good" the current release. The staging
    // reading does reach the billing: the same words billed AFTER the film ("Grease - Musical Monday") are denied
    val grease = Seq(F(621, "Grease", 1978, "Randal Kleiser", 110, 40, countries = Seq("US")),
      F(9037, "Grease 2", 1982, "Patricia Birch", 115, 15, countries = Seq("US")))
    val monday = listing(UkRoster("TheForumNorthallerton"), "Musical Monday: Grease")
    val plain = Seq(Multikino, Helios, KinoApollo, Rialto, KinoMikro).map(listing(_, "Grease", Some(1978), Some("Randal Kleiser"), Some(110)))
    val g = shipped(monday +: plain, grease).decisionOf(monday.key)
    withClue(g.render)(g.film shouldBe Some(TmdbId(621)))
    val wicked = Seq(F(967941, "Wicked: For Good", 2025, "Jon M. Chu", 137, 60, countries = Seq("US")), F(402431, "Wicked", 2024, "Jon M. Chu", 160, 70, countries = Seq("US")))
    val screen = listing(UkRoster("TheForumNorthallerton"), "Stage & Screen: Wicked: For Good")
    val w = shipped(Seq(screen), wicked).decisionOf(screen.key)
    thePoint {
      withClue(w.render)(w.film shouldBe Some(TmdbId(967941)))
    }
  }

  "A billing naming a film by a piece its title spells with stops" should "take no film when another piece is billed beside it" in {
    // PL Kino Alternatywy (prod 2026-10-14, labelled wrong): 'Okładka „AI – rewolucja czy zagrożenie”', a debate, took
    // Spielberg's "A.I." — the piece "AI" is its title's letters, which a word-for-word reading of the billing missed
    val films = Seq(F(644, "A.I. Sztuczna inteligencja", 2001, "Steven Spielberg", 146, 30, alternatives = Seq("A.I."), countries = Seq("US"),
      original = Some("A.I. Artificial Intelligence")), F(1781306, "AI", 2026, "Someone", 90, 1), F(333670, "Ai", 2008, "Another", 80, 1))
    val raw = "Okładka „AI – rewolucja czy zagrożenie”"
    val debate = listing(KinoMuza, raw).copy(title = "AI – rewolucja czy zagrożenie", cleanTitle = "AI – rewolucja czy zagrożenie")
    val d = shipped(Seq(debate), films).decisionOf(debate.key)
    withClue(d.render)(d.film shouldBe None)
    val spielberg = Film("A.I. Sztuczna inteligencja", Some("A.I. Artificial Intelligence"), Seq("A.I."), Some(2001))
    thePoint {
      ListingShape.billedBeside(debate, Seq(spielberg)).isDefined shouldBe true
    }
  }

  "A billing a feed's copied original title names only by one word run into another" should "not take that film" in {
    // DE Centraltheater Brake (prod 2026-10-14, labelled wrong): "RAY WILSON", the former Genesis singer's concert, which
    // Cineamo links to the 1944 "Wilson" (84084m) and copies that title as its original: the copy named "Wilson - Der
    // Weltverbesserer" (2017), and the billing names it only by the surname a first name runs into
    val films = Seq(F(346681, "Wilson - Der Weltverbesserer", 2017, "Craig Johnson", 94, 12, original = Some("Wilson")),
      F(475186, "Wilson", 2017, "Someone", 90, 1), F(84084, "Wilson", 1944, "Henry King", 154, 1))
    val concert = listing(KinoMuza, "RAY WILSON").copy(originalTitle = Some("Wilson"), catalogueIds = Seq(CatalogueId("cineamo", "84084m")))
    val d = shipped(Seq(concert), films).decisionOf(concert.key)
    withClue(d.render)(d.film should not be Some(346681))
  }

  "A whole title one of whose pieces a search's only film reads the other way round" should "not take that film" in {
    // UK Watershed Bristol (prod 2026-10-14, labelled wrong): "About Time: Once Upon a Time (15)", an episode of John
    // Berger's 1985 series, took "Once Upon a Time… All About My Mother" (2012), its search's only film, which carries
    // every word of the billing, but its "About Time" the other way round, in "… All About My Mother"
    val films = Seq(F(640160, "Once Upon a Time… All About My Mother", 2012, "Someone", 60, 1))
    val berger = listing(UkRoster("PictureHouseUckfield"), "About Time: Once Upon a Time")
    val d = shipped(Seq(berger), films).decisionOf(berger.key)
    withClue(d.render)(d.film shouldBe None)
    // a billing's words in the film's order still take it ("Dzień Dziecka księdza Kaczkowskiego")
    val kaczkowski = Seq(F(1395000, "Dzień Dziecka księdza Jana Kaczkowskiego", 2024, "Someone", 80, 1))
    val ordered = listing(KinoMuza, "Dzień Dziecka księdza Kaczkowskiego")
    shipped(Seq(ordered), kaczkowski).decisionOf(ordered.key).film shouldBe Some(TmdbId(1395000))
    // a billing of one piece, its banner after the work (UK Hebden Bridge's "GÖTTERDÄMMERUNG Royal Opera"), still does
    val ring = Seq(F(1702769, "Royal Ballet & Opera 2026/27: Götterdämmerung", 2027, "", 0, 0.5))
    val banner = listing(UkRoster("PictureHouseUckfield"), "GÖTTERDÄMMERUNG Royal Opera")
    shipped(Seq(banner), ring).decisionOf(banner.key).film shouldBe Some(TmdbId(1702769))
    // nor a piece whose words one part of the title holds in a translation's order: DE Cinema Wolfhagen's "National Opera
    // Paris: Schwanensee" is TMDB's "Opéra national de Paris 2024: Schwanensee", its search's only film (convergence
    // 38670105172, labelled right)
    val swan = Seq(F(1319440, "Opéra national de Paris 2024: Schwanensee", 2024, "", 139, 1, countries = Seq("FR", "CA")))
    val paris = listing(KinoMuza, "National Opera Paris: Schwanensee")
    val p = shipped(Seq(paris), swan).decisionOf(paris.key)
    thePoint {
      withClue(p.render)(p.film shouldBe Some(TmdbId(1319440)))
    }
  }

  "Nowe Horyzonty's 83-minute Your Name re-release" should "take Shinkai's film, whose record carries the English title it publishes" in {
    // §15.8 listed it as a known regression: the r5 artefact VETOED it (0.06 < the certified cut)
    // against a hand-built record titled only "Twoje imię", so its original title "Your Name
    // (re-release)" read as disjoint (−2.94) beside 83 minutes against 106 (−3.26). TMDB's record
    // (recording 36224654409, the PL tree's 372058) carries "Your Name" among its titles: the
    // original title is the film's, decorated, and the shipped artefact takes it on its director.
    val films = Seq(F(372058, "Twoje imię.", 2016, "Makoto Shinkai", 106, 30, Seq("Twoje imię", "Your Name", "Kimi no Na wa.")))
    val nh = Listing(KinoMuza, ListingKey.Published(KinoMuza.displayName, "Twoje imię", None, Seq("Makoto Shinkai")), "Twoje imię",
      "Twoje imię", "Twoje imię", None, Seq("Makoto Shinkai"), Some(83), None, Some("Your Name (re-release)"))
    val d = IdentityResolver.resolve(Seq(nh), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(nh.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(372058)))
  }

  "A re-release whose listing publishes its screening year" should "not veto the film its same director made" in {
    // Helios RePlay and Splat!FilmFest list Ken Russell's 1971 "Diabły" with the screening's year,
    // 2026, in the year field. The director is the same person: the year dates the screening, not
    // another film, so it scores against the film but never vetoes it.
    val films = Seq(F(31767, "Diabły", 1971, "Ken Russell", 111, 5))
    val dated = Seq(Multikino, Helios).map(listing(_, "Diabły", Some(2026), Some("Ken Russell"), Some(114)))
    val r = IdentityResolver.resolve(dated, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    dated.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(31767))))
  }

  it should "take that director's film even though the screening year counts against it in the score" in {
    // PL Kinoteka publishes its screening year, 2026, for retrospective titles: Veit Helmer's 1999
    // "Tuvalu" with its director and runtime, and Ken Russell's 1971 "Diabły" in a festival banner.
    // The year no longer vetoed them, but its −7.77 still sank them below the cut (5.8%, 27.3%).
    val films = Seq(F(8076, "Tuvalu", 1999, "Veit Helmer", 101, 5), F(31767, "Diabły", 1971, "Ken Russell", 111, 5))
    val tuvalu = listing(Multikino, "Tuvalu", Some(2026), Some("Veit Helmer"), Some(101))
    val devils = listing(Helios, "Diabły | Splat!FilmFest", Some(2026), Some("Ken Russell"), Some(111)).copy(originalTitle = Some("The Devils"))
    val r = IdentityResolver.resolve(Seq(tuvalu, devils), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(r.decisionOf(tuvalu.key).render)(r.decisionOf(tuvalu.key).film shouldBe Some(TmdbId(8076)))
    withClue(r.decisionOf(devils.key).render)(r.decisionOf(devils.key).film shouldBe Some(TmdbId(31767)))
  }

  it should "not take that director's film for a programme whose title only starts with it" in {
    // PL, Kino Nowe Horyzonty's 2026 double bill "Basia. Humor w paski mam + Kocia Szajka. Tajemnica
    // zniknięcia śledzi", credited to Marcin Wasilewski, whose 2018 "Basia" its title merely starts
    // with (`decorated`). The title is not that film's title, so its 2026 is not a screening year
    // of it: the year stays a fact, and the programme is not the 2018 film.
    val films = Seq(F(634598, "Basia", 2018, "Marcin Wasilewski", 0, 1))
    val bill  = listing(Multikino, "Basia. Humor w paski mam + Kocia Szajka. Tajemnica zniknięcia śledzi", Some(2026),
      Some("Marcin Wasilewski"), Some(53))
    val d = IdentityResolver.resolve(Seq(bill), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(bill.key)
    withClue(d.render)(d.film shouldBe None)
  }

  it should "keep Patria's Provazník apart from Kino Marzenie's Wajda under one title" in {
    // PL "Dyrygent" (moved here from MixedClustersSpec, whose capture no longer holds the cluster: the 2026-10-06
    // re-capture's model takes it): Patria's page credits Ondřej Provazník (106′: his 2025 "Broken Voices"), Kino
    // Marzenie's "DYRYGENT - POŁĄCZONY Z KONCERTEM MUZYKI NA ŻYWO" Andrzej Wajda (1980, 97′); the title and its segment
    // join them, the listings' own facts keep them apart, each part taking its own director's film
    val films = Seq(F(95269, "Dyrygent", 1980, "Andrzej Wajda", 102, 1.3, alternatives = Seq("The Conductor")),
      F(1483477, "Dyrygent", 2025, "Ondřej Provazník", 104, 2.5, alternatives = Seq("Broken Voices")))
    val patria   = listing(Multikino, "Dyrygent", None, Some("Ondřej Provazník"), Some(106))
    val marzenie = listing(Helios, "DYRYGENT - POŁĄCZONY Z KONCERTEM MUZYKI NA ŻYWO", Some(1980), Some("Andrzej Wajda"), Some(97))
    val r = IdentityResolver.resolve(Seq(patria, marzenie), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(Seq(patria, marzenie).map(l => r.decisionOf(l.key).render).mkString("\n")) {
      together(r, patria, marzenie) shouldBe false
      r.decisionOf(patria.key).film shouldBe Some(TmdbId(1483477))
      r.decisionOf(marzenie.key).film shouldBe Some(TmdbId(95269))
    }
  }

  it should "take a silent film its billing screens to live music" in {
    // PL Kino Wisła (prod mirror 2026-10-20): "PANTEON - Gabinet Doktora Caligari | muzyka na żywo" credits Robert Wiene
    // and 1920. Live music is how a silent film is screened, not a performance the film is not; Kino Muranów's
    // "Gabinet doktora Caligari z muzyką Jozefa van Wissema na żywo" takes 234 in prod
    val films = Seq(F(234, "Gabinet doktora Caligari", 1920, "Robert Wiene", 77, 3.5, alternatives = Seq("The Cabinet of Dr. Caligari")))
    val l = listing(Multikino, "PANTEON - Gabinet Doktora Caligari | muzyka na żywo", Some(1920), Some("Robert Wiene"), Some(100))
    val d = IdentityResolver.resolve(Seq(l), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(234)))
  }

  it should "not take by pooled evidence a film the title names only within another candidate's longer title" in {
    // PL Terminal Kultury Gocław (re-capture 2026-10-06, served in prod): "Kacper i Emma – najlepsi przyjaciele Edukacja
    // Młode Horyzonty" is the 2013 "Kacper i Emma: Najlepsi przyjaciele"; the pooled evidence took the 2026 short
    // "Najlepsi przyjaciele", which the billing names only as part of the 2013 film's title
    val films = Seq(F(1694947, "Najlepsi przyjaciele", 2026, "Roman Kraiński", 14, 2.5), F(171658, "Kacper i Emma: Najlepsi przyjaciele", 2013,
      "Arne Lindtner Næss", 74, 0.8))
    val l = listing(Multikino, "Kacper i Emma – najlepsi przyjaciele Edukacja Młode Horyzonty")
    val d = IdentityResolver.resolve(Seq(l), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    withClue(d.render)(d.film should not be Some(1694947))
  }

  it should "not take one of two works a lecture's billing quotes" in {
    // PL Kino Kinematograf (re-capture 2026-10-06, served in prod): a lecture billing „Bestia” (Hertz, 1917) and „Cud nad
    // Wisłą” (Bolesławski, 1921) — two quoted works, a programme, not the 1917 film the model took (labelled wrong)
    val films = Seq(F(319754, "Bestia", 1917, "Aleksander Hertz", 0, 1))
    // the country's title rules leave the first work's quote, its year and director: the venue's raw title still quotes both
    val raw = "Akademia Polskiego Filmu: wykład dr. Łukasza Biskupskiego: „Bestia”, reż. Aleksander Hertz (1917), " +
      "„Cud nad Wisłą”, reż. Ryszard Bolesławski (1921)"
    val cleaned = "Akademia Polskiego Filmu: wykład dr. Łukasza Biskupskiego: „Bestia”"
    val lecture = listing(Multikino, cleaned, Some(1917), Some("Aleksander Hertz")).copy(rawTitle = raw)
    val d = IdentityResolver.resolve(Seq(lecture), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(lecture.key)
    withClue(d.render)(d.film shouldBe None)
    // one quoted work is that work
    val one = listing(Multikino, cleaned, Some(1917), Some("Aleksander Hertz")).copy(rawTitle = "Akademia Polskiego Filmu: „Bestia”, reż. Aleksander Hertz (1917)")
    thePoint {
      IdentityResolver.resolve(Seq(one), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(one.key).film shouldBe Some(TmdbId(319754))
      // a quoted programme beside one dated work bills that work (PL Wajda retrospective „10 na 10”: „Pan Tadeusz” (1999))
      BillingParse("„10 na 10”. Przegląd filmów Andrzeja Wajdy: „Pan Tadeusz” (1999)").quotesSeveralDated shouldBe false
    }
  }

  it should "take no film the billing names as one piece beside another thing, unless the listing states the film's facts" in {
    // DE (the convergence legs' takes, 2026-10-14, labelled wrong): an actor's reading of the novel, taken as Hitchcock's film
    // its second piece names; a film its venue dates is the film, whatever the billing says beside it
    val films = Seq(F(11219, "Immer Ärger mit Harry", 1955, "Alfred Hitchcock", 99), F(509, "Notting Hill", 1999, "Roger Michell", 124),
      F(1503762, "Rozważna i romantyczna", 2026, "Joanna Kos", 110), F(1585, "It's a Wonderful Life", 1946, "Frank Capra", 131))
    def decided(l: Listing, also: Listing*) =
      IdentityResolver.resolve(l +: also, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    def billed(raw: String, year: Option[Int] = None) = listing(KinoMuza, raw, year)
    val reading = decided(billed("Jens Wawrczeck - Immer Ärger mit Harry"))
    withClue(reading.render)(reading.film shouldBe None)
    reading.explanation.mkString(" ") should include("'jens wawrczeck' is billed beside 'Immer Ärger mit Harry'")
    decided(billed("Immer Ärger mit Harry")).film shouldBe Some(TmdbId(11219))
    // PL (MatchedTakesLabelSpec's known wrong): a talk on the Day of the Dead at a travel festival, its title the film's
    // original title
    val terra = Seq(F(378112, "Salma w krainie dusz", 2019, "Carlos Gutiérrez Medrano", 95, original = Some("Día de Muertos")))
    def festival(raw: String) = {
      val l = listing(KinoMuza, raw)
      IdentityResolver.resolve(Seq(l), new FilmTable(terra, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    festival("Dia de Muertos").film shouldBe Some(TmdbId(378112))
    festival("24. Festiwal TERRA - DIA DE MUERTOS - MEKSYKAŃSKI DZIEŃ ZMARŁYCH").film shouldBe None
    decided(billed("Notting Hill - Lady's Night")).film shouldBe None
    // the venue's year agrees with the film's (DE "Notting Hill - Lady's Night" [1999]): the film, at a ladies' night
    decided(billed("Notting Hill - Lady's Night", Some(1999))).film shouldBe Some(TmdbId(509))
    // a film five other venues bill under its title with its year and director, beside a programme's banner (PL "Rozważna i
    // romantyczna | DZIEŃ PRZEPIĘKNYCH KOBIET", 75 venues), and a piece the corpus bills beside three titles: a venue's
    // offer, not another thing
    val ladies = "Rozważna i romantyczna | DZIEŃ PRZEPIĘKNYCH KOBIET"
    // the venue's rules search it without its banner, as PL's do
    val searched = billed(ladies).copy(searchTitle = Some("Rozważna i romantyczna"))
    decided(searched).film shouldBe None
    val elsewhere = Seq(Helios, KinoApollo, Multikino, Rialto, KinoMikro).map(listing(_, "Rozważna i romantyczna", Some(2026), Some("Joanna Kos")))
    val widely = decided(searched, elsewhere*)
    withClue(widely.render)(widely.film shouldBe Some(TmdbId(1503762)))
    decided(billed("It's A Wonderful Life - Pay What You Feel"), billed("Elf - Pay What You Feel"), billed("Home Alone - Pay What You Feel"))
      .film shouldBe Some(TmdbId(1585))
    // the piece another title of the film: one IMDb lists it under (DE "Épines du Sahel - Die Dornen der Sahelzone")
    def sahel(also: Seq[String]) = {
      val l = billed("Épines du Sahel - Die Dornen der Sahelzone")
      IdentityResolver.resolve(Seq(l), new FilmTable(Seq(F(1216084, "Épines du Sahel", 2023, "Boubakar Diallo", 90, imdbTitles = also)), normalizer),
        normalizer, ResolveInputs.Unpinned).decisionOf(l.key).film
    }
    sahel(Nil) shouldBe None
    sahel(Seq("Die Dornen der Sahelzone")) shouldBe Some(TmdbId(1216084))
    // a programme's initials (PL "Kopnięci w czasie|Fks", a seniors' film club)
    decided(billed("Notting Hill|Fks")).film shouldBe Some(TmdbId(509))
    // a piece naming the venue (PL Kino Amondo's "Punku | Peruwiańskie pożegnanie lata w Amondo")
    decided(billed("Notting Hill | Pożegnanie lata w Muzie")).film shouldBe None
    decided(billed("Notting Hill | Pożegnanie lata z Kinem Muza")).film shouldBe Some(TmdbId(509))
    // two of a family's titles carry it: a venue's programme (PL Kino Kosmos' 1976 films, "Złote gody")
    val kosmos = Seq(F(51857, "Nakarmić kruki", 1976, "Carlos Saura", 107), F(891, "Wszyscy ludzie prezydenta", 1976, "Alan J. Pakula", 138))
    val crows  = listing(KinoMuza, "Nakarmić kruki | Złote gody")
    val golden = IdentityResolver.resolve(Seq(crows, listing(KinoMuza, "Wszyscy ludzie prezydenta | Złote gody")),
      new FilmTable(kosmos, normalizer), normalizer, ResolveInputs.Unpinned)
    thePoint {
      withClue(golden.decisionOf(crows.key).render)(golden.decisionOf(crows.key).film shouldBe Some(TmdbId(51857)))
      IdentityResolver.resolve(Seq(crows), new FilmTable(kosmos, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(crows.key)
        .film shouldBe None
    }
  }

  it should "take a current release, or a foreign film billed first under its untranslated title, beside another piece" in {
    // DE rights billedBeside lost on the model's takes (2026-10-14): a 2026 documentary billed with its subtitle at ten venues,
    // a 1962 Turkish film billed with the venue's own German title
    def decided(raw: String, film: F, screened: Option[Int] = Some(2026)) = {
      val l = listing(KinoMuza, raw).copy(screenings = ScreeningDays.of(screened.map(java.time.LocalDate.of(_, 10, 16)).toSeq))
      IdentityResolver.resolve(Seq(l), new FilmTable(Seq(film), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    val unterbiberger = F(1559083, "Über Unterbiberger", 2026, "Lukas Schöffel", 92)
    val current = decided("Über Unterbiberger - Vom Woid in die Welt", unterbiberger)
    withClue(current.render)(current.film shouldBe Some(TmdbId(1559083)))
    decided("Über Unterbiberger - Vom Woid in die Welt", unterbiberger, screened = Some(2028)).film shouldBe None
    decided("Über Unterbiberger - Vom Woid in die Welt", unterbiberger, screened = None).film shouldBe None
    // as prod's model reads it (ModelRead: lean, its season and first day's year alone): read off its first DAY, the
    // current-release test never passed in prod and its ten venues kept no film (LeanWholeGuard, recording 528, 10-21)
    val lean = listing(KinoMuza, "Über Unterbiberger - Vom Woid in die Welt").copy(screenings = ScreeningDays.ofSeason(java.time.LocalDate.of(2026, 10, 16)))
    val leanly = IdentityResolver.resolve(Seq(lean), new FilmTable(Seq(unterbiberger), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(lean.key)
    withClue(leanly.render)(leanly.film shouldBe Some(TmdbId(1559083)))
    ScreeningDays.ofSeason(java.time.LocalDate.of(2027, 2, 1)).firstYear shouldBe Some(2027)
    val bread = F(1140985, "Ekmek Parası", 1962, "Atıf Yılmaz", 80, countries = Seq("TR"), original = Some("Ekmek Parası"))
    val untranslated = decided("Ekmek parası - Geld für's Brot", bread)
    withClue(untranslated.render)(untranslated.film shouldBe Some(TmdbId(1140985)))
    // not one TMDB knows by a local title, nor the venue's own country's film, nor one billed after other pieces
    decided("Ekmek parası - Geld für's Brot", bread.copy(original = Some("Bread Money"))).film shouldBe None
    decided("Ekmek parası - Geld für's Brot", bread.copy(countries = Seq("TR", "PL"))).film shouldBe None
    decided("Orhan Gencebay - Konser - Ekmek parası", bread).film shouldBe None
    // or billed as one of two pieces under its title in another language (DE "LÍDA BAAROVÁ – DOOMED BEAUTY", a Czech film
    // TMDB titles "Doomed Beauty" in English alone)
    val doomed = F(378814, "Zkáza krásou", 2016, "Filip Renč", 106, countries = Seq("CZ"), original = Some("Zkáza krásou"),
      alternatives = Seq("Doomed Beauty"))
    val subject = decided("LÍDA BAAROVÁ – DOOMED BEAUTY", doomed)
    withClue(subject.render)(subject.film shouldBe Some(TmdbId(378814)))
    // not one titled so FIRST, a namesake's foreign title beside a travelogue's subtitle (DE "Patagonien – Durch die
    // Wildnis bis nach Feuerland", taken as the Italian "Patagonia" IMDb also titles "Patagonien")
    val patagonia = F(1010170, "Patagonia", 2023, "Simone Bozzelli", 112, countries = Seq("IT"), original = Some("Patagonia"),
      alternatives = Seq("Patagonien"))
    decided("Patagonien – Durch die Wildnis bis nach Feuerland", patagonia).film shouldBe None
    // a film of a country speaking the venue's language carries its title, so it being its original keeps nothing: UK
    // Pavilions Teignmouth's "The Wizard Of Oz - Hot Rock", a touring pantomime, is not the 1939 US film (2026-10-14)
    val uk = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.country == models.Country.UnitedKingdom)).get
    val oz = F(630, "The Wizard of Oz", 1939, "Victor Fleming", 102, countries = Seq("US"), original = Some("The Wizard of Oz"))
    def inUk(raw: String) = {
      val l = listing(uk, raw).copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 12, 16))))
      IdentityResolver.resolve(Seq(l), new FilmTable(Seq(oz), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    inUk("The Wizard Of Oz - Hot Rock").film shouldBe None
    // nor is a current release one when the piece beside it names a pantomime, a staging: UK "CBeebies Panto 2026: Treasure
    // Island", the BBC's panto at 106 venues, took Ridley Scott's 2027 "Treasure Island" (a current release) whenever TMDB's
    // search ranked it first (prod 2026-10-17, 212 listings), and none whenever the dated 1950 film led
    val treasure = F(1710881, "Treasure Island", 2027, "Ridley Scott", 120, countries = Seq("US"), original = Some("Treasure Island"))
    def panto(raw: String, year: Option[Int] = None) = {
      val l = listing(uk, raw, year = year).copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 11, 21))))
      IdentityResolver.resolve(Seq(l), new FilmTable(Seq(treasure), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    val bbc = panto("CBeebies Panto 2026: Treasure Island")
    withClue(bbc.render)(bbc.film shouldBe None)
    panto("The CBeebies Pantomime: Treasure Island").film shouldBe None
    // nor when a venue publishes the panto's own season, a year off the film's: Hyde Park Picture House's 2026 joined the
    // Flicks listings' family and took the 2027 film for 36 venues (prod 2026-10-21; the user's review 10-21: an event)
    val dated = panto("CBeebies Panto 2026: Treasure Island", year = Some(2026))
    withClue(dated.render)(dated.film shouldBe None)
    // the film itself, billed alone, is still taken
    panto("Treasure Island").film shouldBe Some(TmdbId(1710881))
    // nor is the staged show's OWN record, titled as the pantomime it bills: BEAM Hertford's "CBeebies Panto: Treasure
    // Island" [2026, 60′] and Lonsdale Alhambra Penrith's [75′] took TMDB's "Cbeebies Panto: Treasure Island" (2026, 75′, Andy
    // Day) as their exact top hit (prod 2026-10-21); the user's review 10-21: not a match, a pantomime is an event
    val show = F(1785679, "Cbeebies Panto: Treasure Island", 2026, "", 75, 0.4, original = Some("Cbeebies Panto: Treasure Island"))
    def staged(raw: String, year: Option[Int], runtime: Int) = {
      val l = listing(uk, raw, year = year, runtime = Some(runtime)).copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 11, 21))))
      IdentityResolver.resolve(Seq(l), new FilmTable(Seq(show), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    val hertford = staged("CBeebies Panto: Treasure Island", Some(2026), 60)
    withClue(hertford.render)(hertford.film shouldBe None)
    val penrith = staged("Cbeebies Panto: Treasure Island", None, 75)
    withClue(penrith.render)(penrith.film shouldBe None)
    // nor is a title in the venue's OWN language a foreign one left untranslated, whichever country TMDB files the film
    // under, nor a piece naming the venue's town its venue's offer: DE Trifthof Kinocenter's (Weilheim in Oberbayern)
    // "Gegen das Vergessen - Weilheim in der Zeit des Nationalsozialismus", a local documentary, is not Toscano's 2015
    // "Gegen das Vergessen", a US record of that German original title (10-18)
    val germany = models.Cinema.all.find(_.displayName == "Trifthof Kinocenter").get
    val forgetting = F(599503, "Gegen das Vergessen", 2015, "Luigi Toscano", 85, countries = Seq("US"), original = Some("Gegen das Vergessen"),
      alternatives = Seq("Lest We Forget"))
    def inGermany(raw: String, film: F) = {
      val l = listing(germany, raw).copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 11, 8))))
      IdentityResolver.resolve(Seq(l), new FilmTable(Seq(film), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    val local = inGermany("Gegen das Vergessen - Weilheim in der Zeit des Nationalsozialismus", forgetting)
    withClue(local.render)(local.film shouldBe None)
    // a foreign title the venue translates beside it still keeps its film there
    inGermany("Ekmek parası - Geld für's Brot", bread).film shouldBe Some(TmdbId(1140985))
    // a billing listing several works by name is a programme, whatever its first piece's current film: DE Apollo Aachen's
    // "Retro - An Undiscovered World, Running High, Carrying Dreams: The Weight Between", four shorts
    val retro = F(1265827, "Retro", 2025, "A. Director", 15) // a stand-in record: a 2025 short
    decided("Retro - An Undiscovered World, Running High, Carrying Dreams: The Weight Between", retro).film shouldBe None
    // PL Kino Kosmos' 1976 films under its "Złote gody" programme, each its own family beside the film's plain billings
    // elsewhere: a piece the corpus bills beside two whole titles is the venue's
    val kosmos = Seq(F(51857, "Nakarmić kruki", 1976, "Carlos Saura", 107), F(891, "Wszyscy ludzie prezydenta", 1976, "Alan J. Pakula", 138))
    val crows  = listing(KinoMuza, "Nakarmić kruki | Złote gody")
    val corpus = Seq(crows, listing(KinoMuza, "Wszyscy ludzie prezydenta | Złote gody"), listing(Helios, "Nakarmić kruki", Some(1976)),
      listing(Helios, "Wszyscy ludzie prezydenta", Some(1976)))
    val golden = IdentityResolver.resolve(corpus, new FilmTable(kosmos, normalizer), normalizer, ResolveInputs.Unpinned)
    thePoint {
      withClue(golden.decisionOf(crows.key).render)(golden.decisionOf(crows.key).film shouldBe Some(TmdbId(51857)))
    }
  }

  it should "read a billing naming a film by the works of two of its titles, one a piece, as that film's" in {
    // DE Kamino's "Ecrire la vie - Writing Life" (recording 38713274617, 10-18): the French documentary's work and its
    // English title's, each before its subtitle — not the Danish "Giv os en chance" TMDB also titles "Writing life"
    val ernaux = F(1518673, "Écrire la vie - Annie Ernaux racontée par des lycéennes et des lycéens", 2026, "", 90, popularity = 1.0,
      countries = Seq("FR"), alternatives = Seq("Writing Life – Annie Ernaux Through the Eyes of High School Students"))
    val danish = F(1579323, "Giv os en chance", 2025, "", 0, popularity = 1.0, countries = Seq("DK"), alternatives = Seq("Writing life"))
    val germany = models.Cinema.all.find(c => models.City.forCinema(c).exists(_.country == models.Country.Germany)).get
    val l = listing(germany, "Ecrire la vie - Writing Life").copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 11, 2))))
    val d = IdentityResolver.resolve(Seq(l), new FilmTable(Seq(ernaux, danish), normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    withClue(d.render)(d.film should not be Some(1579323))
    def bills(raw: String, film: F) = IdentityMeasures.billsWorksOfTwoTitles(Evidence.of(listing(germany, raw), None).measured,
      Film(film.title, alternativeTitles = film.alternatives))
    thePoint {
      bills("Ecrire la vie - Writing Life", ernaux) shouldBe true
      // one piece the work of one title only names the film by it, as a fragment does
      bills("Ecrire la vie - Ein Abend mit Annie Ernaux", ernaux) shouldBe false
      bills("Ecrire la vie - Writing Life", danish) shouldBe false
    }
  }

  it should "take neither of two quoted works a conjunction joins, a double bill" in {
    // PL KINOMUZEUM (suspect audit 2026-10-13, served in prod): Chytilová's "Owoce rajskich drzew spożywamy" billed with
    // her "Mieszkanie" — taken as the 1970 film alone by the calibrated rule (labelled wrong)
    val films = Seq(F(80080, "Owoce rajskich drzew spożywamy", 1970, "Věra Chytilová", 99, 3))
    // the venue states both works' directors, the year and running time of the second
    def decided(raw: String) = {
      val l = listing(Multikino, raw, Some(1970), Some("Věra Chytilová"), Some(109)).copy(directors = Seq("Jan Švankmajer", "Věra Chytilová"))
      IdentityResolver.resolve(Seq(l), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(l.key)
    }
    val bill = decided("„Mieszkanie” i „Owoce rajskich drzew spożywamy”")
    withClue(bill.render)(bill.film shouldBe None)
    BillingParse("MAF: \"Obcy\" oraz \"Milcząca Przyjaciółka\"").quotesTwoJoined shouldBe true
    // one quoted work is that work, and two quotes a conjunction does not join are a work and its programme
    decided("Kino Kobiet: „Owoce rajskich drzew spożywamy”").film shouldBe Some(TmdbId(80080))
    BillingParse("„10 na 10”. Przegląd filmów Andrzeja Wajdy: „Pan Tadeusz” (1999)").quotesTwoJoined shouldBe false
    // words after the two say what they are: an exhibition beside the film (the fixture corpus' PL Kumotry)
    BillingParse("\"Kumotry\" i \"All The Diamonds\": wystawa i film w dialogu").quotesTwoJoined shouldBe false
  }

  it should "still take the same director's film of the listing's year when both are there" in {
    val films = Seq(F(10234, "Funny Games", 1997, "Michael Haneke", 108, 8), F(8461, "Funny Games", 2007, "Michael Haneke", 111, 9))
    val dated = listing(Multikino, "Funny Games", Some(2007), Some("Michael Haneke"), Some(111))
    IdentityResolver.resolve(Seq(dated), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
      .decisionOf(dated.key).film shouldBe Some(TmdbId(8461))
  }

  it should "keep the year of a revival whose runtime is not the film's" in {
    // DE Gloria Palast and Roxy Kinos: "MET Opera Live im Kino: Manon", 2027, Laurent Pelly, 264
    // minutes — the Met's 2026/27 revival of Pelly's staging. His 2019 recording of it runs 232: a
    // re-release is the same cut, so a runtime half an hour off makes the 2027 another production's
    // year, not the 2019 film's screening year.
    val films = Seq(F(616147, "The Metropolitan Opera: Manon", 2019, "Laurent Pelly", 232, 1))
    val revival = Seq(Multikino, Helios).map(listing(_, "MET Opera Live im Kino: Manon", Some(2027), Some("Laurent Pelly"), Some(264)))
    val r = IdentityResolver.resolve(revival, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    revival.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe None))
  }

  it should "still veto a film of that title another director made decades before" in {
    val films = Seq(F(31767, "Diabły", 1971, "Ken Russell", 111, 5))
    val other = listing(Multikino, "Diabły", Some(2026), Some("Someone Else"), Some(95))
    IdentityResolver.resolve(Seq(other), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
      .decisionOf(other.key).film shouldBe None
  }

  "A listing whose original title only repeats its own title" should "not deny its credited siblings' film" in {
    // UK: five credited "Terminator 2: Judgment Day" listings and Everyman's "Cellar Door x
    // ThoughtBubble presents: Terminator 2: Judgment Day", whose original-title field repeats that
    // title. The repeat is the title again, not a second fact: read as one, it scored as a segment
    // against 280, denied it for the whole cluster, and the vote took The Terminator (1984).
    val films    = Seq(F(280, "Terminator 2: Judgment Day", 1991, "James Cameron", 137, 40), F(218, "The Terminator", 1984, "James Cameron", 108, 35))
    val credited = Seq(Multikino, Helios, KinoApollo, Rialto).map(listing(_, "Terminator 2: Judgment Day", director = Some("James Cameron"), runtime = Some(137)))
    val title    = "Cellar Door x ThoughtBubble presents: Terminator 2: Judgment Day"
    val echo     = listing(KinoMuza, title).copy(originalTitle = Some("Cellar Door x ThoughtBubble Presents: Terminator 2: Judgment Day"))
    val r = IdentityResolver.resolve(credited :+ echo, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    (credited :+ echo).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(218)))
    credited.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(280))))
    r.violations shouldBe 0
  }

  it should "never have that repeat veto the film on its own" in {
    // Alone, the repeat was the one fact the listing compared, and it scored against 280
    // (originalTitle=segment): a veto that reached every sibling. A repeat is the title again,
    // and a title relation alone never vetoes.
    val films = Seq(F(280, "Terminator 2: Judgment Day", 1991, "James Cameron", 137, 40), F(218, "The Terminator", 1984, "James Cameron", 108, 35))
    val echo  = listing(KinoMuza, "Cellar Door x ThoughtBubble presents: Terminator 2: Judgment Day")
      .copy(originalTitle = Some("Cellar Door x ThoughtBubble Presents: Terminator 2: Judgment Day"))
    val d = IdentityResolver.resolve(Seq(echo), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(echo.key)
    withClue(d.render)(d.basis should not be ResolverDecision.Basis.Vetoed)
  }

  it should "not veto the film when it is the listing's title cut short" in {
    // UK, 271 BTS "… IN BUENOS AIRES / SÃO PAULO: LIVE VIEWING" listings whose original-title field
    // is the same title truncated to "…: Live": scored as a fragment of the record's full title, it
    // vetoed the exact, rank-1 record. A truncated copy is the title again, not a second fact.
    val films = Seq(F(1770237, "BTS World Tour 'Arirang' in Buenos Aires: Live Viewing", 2026, "", 0, 20))
    val relay = listing(KinoMuza, "BTS WORLD TOUR 'ARIRANG' IN BUENOS AIRES: LIVE VIEWING", director = Some("Jungjae HA"), runtime = Some(195))
      .copy(originalTitle = Some("BTS World Tour 'ARIRANG' In Buenos Aires: Live"))
    val d = IdentityResolver.resolve(Seq(relay), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(relay.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(1770237)))
  }

  "An exact top hit whose record credits nobody and states no runtime" should
    "not be out-ranked on those facts by a record its title does not name" in {
    // ES, Ocine's "BTS WORLD TOUR 'ARIRANG' IN BUENOS AIRES: LIVE VIEWING" ×8, crediting "Jungjae HA"
    // and 195 minutes: TMDB's Buenos Aires record, the exact rank-1 hit, credits no director and
    // states no runtime. The credit's filmography walk reaches that director's OTHER concerts ("…
    // in Busan", "Permission to Dance on Stage - Seoul"), each crediting him at 195 minutes under a
    // title the listing only overlaps; once "Jungjae HA" and "Ha Jung-jae" read as one person, they
    // out-weighed the exact record on facts it cannot answer, and the top-hit acceptance was
    // withheld. A fact the record does not carry is missing evidence, not evidence against it. The
    // São Paulo listings, whose record credits him, still take theirs.
    val films = Seq(F(1770237, "BTS World Tour 'Arirang'  in Buenos Aires: Live Viewing", 2026, "", 0, 0.953),
                    F(1770234, "BTS World Tour 'Arirang' In São Paulo: Live Viewing", 2026, "Jungjae HA", 0, 0.9572),
                    F(1701849, "BTS WORLD TOUR [ARIRANG] in Busan", 2026, "Jungjae HA", 195, 3.5784),
                    F(939984, "BTS: Permission to Dance on Stage - Seoul", 2022, "Jungjae HA", 195, 3.6096))
    val venues = Seq(Multikino, Helios, KinoApollo, KinoMuza)
    val buenosAires = venues.map(listing(_, "BTS WORLD TOUR 'ARIRANG' IN BUENOS AIRES: LIVE VIEWING", director = Some("Jungjae HA"), runtime = Some(195)))
    val saoPaulo    = venues.map(listing(_, "BTS WORLD TOUR 'ARIRANG' IN SAO PAULO: LIVE VIEWING", director = Some("Jungjae HA"), runtime = Some(195)))
    val r = IdentityResolver.resolve(buenosAires ++ saoPaulo, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, (buenosAires ++ saoPaulo))) {
      buenosAires.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1770237)))
      saoPaulo.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1770234)))
    }
    r.violations shouldBe 0
  }

  "A re-release titled with its screening year" should "not veto the film its credited siblings name" in {
    // 951 US venues list the 1939 film; some spell it "Gone With The Wind (2026)" — the re-release's
    // year, which a bracket year is as often as the film's. A bracket year agrees; it never denies
    // (the label rule's own asymmetry, `IdentityMeasures.ownAgreement`).
    val films = Seq(F(770, "Gone with the Wind", 1939, "Victor Fleming", 238, 20))
    val credited = Seq(Multikino, Helios).map(listing(_, "Gone with the Wind", director = Some("Victor Fleming"), runtime = Some(238)))
    val dated    = Seq(KinoApollo, Rialto).map(listing(_, "Gone With The Wind (2026)"))
    val r = IdentityResolver.resolve(credited ++ dated, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    (credited ++ dated).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(770))))
    r.violations shouldBe 0
  }

  "One member's own denial" should "split that member off, not veto the film for its credited siblings" in {
    // UK, "Ozzy & Black Sabbath: Back to the Beginning": most venues credit the film's director and
    // runtime; one credits another director and a runtime the record contradicts — not apart from
    // its siblings on what they publish, but denying the film for itself — and pooled, that denial
    // used to veto the film for every sibling. The denier stays off it.
    val films    = Seq(F(1515139, "Back to the Beginning", 2026, "Paul Dugdale", 100, 20))
    val credited = Seq(Multikino, Helios, KinoApollo).map(listing(_, "Back to the Beginning", Some(2026), Some("Paul Dugdale"), Some(100)))
    val denier   = listing(Rialto, "Back to the Beginning", None, Some("Tim Van Someren"), Some(140))
    val r = resolve(credited :+ denier, films)
    val shown = (credited :+ denier).map(l => r.decisionOf(l.key).render).distinct.mkString("\n")
    withClue(shown) {
      credited.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(1515139)))
      r.decisionOf(denier.key).film should not be Some(1515139)
      together(r, credited.head, denier) shouldBe false
    }
    r.violations shouldBe 0
  }

  it should "still veto the film when the whole cluster's pooled facts deny it" in {
    // PL, a 2026 double bill beside the same director's older "Basia": the members that publish a
    // year deny the old film on it; the rest publish none. Pooled — the modal year, the median
    // runtime — the cluster itself denies it, so the yearless rest must not take it on the director.
    val films   = Seq(F(1, "Back to the Beginning", 2026, "Paul Dugdale", 100, 20))
    val rest    = listing(Multikino, "Back to the Beginning", None, Some("Paul Dugdale"), Some(100))
    val deniers = Seq(Helios, KinoApollo).map(listing(_, "Back to the Beginning", Some(1990), None, Some(140)))
    val r = resolve(rest +: deniers, films)
    (rest +: deniers).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe None))
  }

  it should "still veto the film for bare siblings whose own facts cannot carry it" in {
    // The same denial beside listings that publish only the title: nothing of their own names the
    // film, so the database's ranking alone never outvotes the credited member.
    val films  = Seq(F(1515139, "Back to the Beginning", 2026, "Paul Dugdale", 100, 20))
    val bare   = Seq(Multikino, Helios, KinoApollo).map(listing(_, "Back to the Beginning"))
    val denier = listing(Rialto, "Back to the Beginning", None, Some("Tim Van Someren"), Some(140))
    val r = resolve(bare :+ denier, films)
    (bare :+ denier).foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe None))
  }

  /** The shipped artefact without its evidence classes: what a bare title scores signal by signal. */
  private val withoutClasses = IdentityCalibration.resolver.copy(evidenceClasses = Nil)
  /** The shipped artefact with one evidence class: an exact top hit with at most `rivals` same-titled rivals. */
  private def withTopHitClass(rivals: Double, base: IdentityCalibration = withoutClasses): IdentityCalibration = {
    import IdentityCalibration.{Condition, EvidenceClass}
    base.copy(evidenceClasses = Seq(EvidenceClass("exact top hit", IdentityMeasures.ListingFilm,
      Seq(Condition("title", in = Seq("exact")), Condition("search.rank", atMost = Some(1)), Condition("rivals", atMost = Some(rivals))),
      probability = 0.99)))
  }

  "A bare exact title TMDB returns first" should "take that film on its evidence class's measured probability" in {
    val films = Seq(F(39264, "Godzilla vs. Megalon", 1973, "Jun Fukuda", 82, 0.6), F(2, "Godzilla vs. Mothra", 1964, "Ishirō Honda", 89, 30))
    val bare  = listing(Rialto, "Godzilla vs. Megalon")
    val before = IdentityResolver.resolve(Seq(bare), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withoutClasses)).decisionOf(bare.key)
    before.film shouldBe None
    before.basis shouldBe ResolverDecision.Basis.BelowThreshold
    val after = IdentityResolver.resolve(Seq(bare), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(0.5))).decisionOf(bare.key)
    thePoint {
      after.film shouldBe Some(TmdbId(39264))
      after.basis shouldBe ResolverDecision.Basis.OwnMatch
      after.confidence shouldBe 0.99
      after.explanation.head should include ("exact top hit")
    }
  }

  it should "not take it past its class: a same-titled rival, a banner, a published fact against it, a rival that fits better" in {
    val megalon = F(39264, "Godzilla vs. Megalon", 1973, "Jun Fukuda", 82, 0.6)
    val remake  = F(7, "Godzilla vs. Megalon", 2031, "Someone Else", 120, 0.5)
    def film(l: Listing, films: Seq[F], rivals: Double) =
      IdentityResolver.resolve(Seq(l), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(rivals))).decisionOf(l.key).film
    // A rival the class was not measured with.
    film(listing(Rialto, "Godzilla vs. Megalon"), Seq(megalon, remake), rivals = 0.5) shouldBe None
    // A banner segment's first hit IS the bare title's exact top hit when the banner names no film
    // (segment-top-hit, 2026-10-02) — but not past the class's other limits, below.
    film(listing(Rialto, "Kino Nocne: Godzilla vs. Megalon"), Seq(megalon), rivals = 0.5) shouldBe Some(TmdbId(39264))
    film(listing(Rialto, "Kino Nocne: Godzilla vs. Megalon"), Seq(megalon, remake), rivals = 0.5) shouldBe None
    // The venue's own runtime weighs against the top hit.
    film(listing(Rialto, "Godzilla vs. Megalon", runtime = Some(150)), Seq(megalon), rivals = 0.5) shouldBe None
    // The rival's facts fit the listing better than the top hit's: the top hit is not taken.
    film(listing(Rialto, "Godzilla vs. Megalon", runtime = Some(120)), Seq(megalon, remake), rivals = 2.5) should not be Some(39264)
  }

  "A bare title whose namesake TMDB dates no release of in the venue's country" should
    "take the namesake released there as its exact top hit, the other no rival" in {
    // PL Kino Kameralne Cafe's bare "Obcy w domu" ×1: TMDB's first hit is the 1986 Polish film, released in Poland;
    // a 1989 US film of that title, never released there, rivalled it and held the top-hit class off.
    val (released, namesake) = (obcyReleasedInPoland, obcyNamesake)
    val bare = listing(Rialto, "Obcy w domu")
    val d = IdentityResolver.resolve(Seq(bare), new FilmTable(Seq(released, namesake), normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(0.5))).decisionOf(bare.key)
    withClue(d.render) {
      d.film shouldBe Some(TmdbId(923171))
      // the explanation names the rival the veto took out, and why
      d.render should include ("as its exact top hit (rival 56669 vetoed: not released in PL, as namesake 923171 is)")
    }
  }

  it should "make the namesake released there no TMDB vote when it takes nothing: the veto adds no evidence for a film" in {
    // PL Kino za Rogiem Cafe's bare "Stan wyjątkowy" ×1: Hřebejk's 2024 film, TMDB's first hit, dates no Polish release;
    // Brešan's 2018 film, ranked under it, does — and stood as the model's best candidate, the agreement's TMDB vote
    // completing IMDb's take of it to a quorum
    val unreleased = F(1325178, "Stan wyjątkowy", 2024, "", 0, 3, releaseCountries = Some("CZ"))
    val released   = F(581759, "Stan wyjątkowy", 2018, "", 0, 1, releaseCountries = Some("PLHR"))
    val bare = listing(Rialto, "Stan wyjątkowy")
    val d = IdentityResolver.resolve(Seq(bare), new FilmTable(Seq(unreleased, released), normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withoutClasses)).decisionOf(bare.key)
    withClue(d.render) {
      d.film shouldBe None
      d.explanation.mkString should include ("vetoed: not released in PL, as namesake 581759 is")
      d.candidate shouldBe None
    }
  }

  it should "make the record a reused page copied no TMDB vote when it takes nothing" in {
    // DE Kino in der Scheune Dresden's "Regio Tales" (prod 2026-10-21): kinoheld's page copies the original title "Heads and
    // Tales" and its director onto an event of the culture centre. The model refused the record (its page reads as reused),
    // yet leaned to it, the agreement's TMDB vote completing Wikidata's take of it to a quorum.
    val copied = F(888084, "Heads and Tales", 2021, "Sai Krishna Enreddy", 95, 0.25)
    val older  = F(326347, "Heads and Tales", 1967, "Someone Else", 90, 1)
    val billed = listing(Rialto, "Regio Tales", director = Some("Sai Krishna Enreddy")).copy(originalTitle = Some("Heads and Tales"))
    val d = shipped(Seq(billed), Seq(copied, older)).decisionOf(billed.key)
    withClue(d.render) {
      d.film shouldBe None
      d.leaning shouldBe None
      d.candidate shouldBe None
    }
  }

  it should "veto nothing the listing's own facts back, nor on release dates TMDB was not asked for, nor when no namesake is released there" in {
    val (released, namesake) = (obcyReleasedInPoland, obcyNamesake)
    def film(l: Listing, films: Seq[F]) =
      IdentityResolver.resolve(Seq(l), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(0.5))).decisionOf(l.key).film
    // The year the venue states is the unreleased namesake's: it is not vetoed, and stays a rival.
    film(listing(Rialto, "Obcy w domu", year = Some(1989)), Seq(released, namesake)) should not be Some(923171)
    // A namesake whose release dates are unknown vetoes nothing.
    film(listing(Rialto, "Obcy w domu"), Seq(released, namesake.copy(releaseCountries = None))) shouldBe None
    // Neither is released in the venue's country: nothing to tell them apart by.
    film(listing(Rialto, "Obcy w domu"), Seq(released.copy(releaseCountries = Some("DE")), namesake)) shouldBe None
    // A title naming its film only by a piece beside a banner is no namesake's: the veto stays out of it, and the
    // listing is decided as if TMDB had dated no release at all.
    val banner = listing(Rialto, "Kino Nocne: Obcy w domu")
    val vetoFree = IdentityResolver.resolve(Seq(banner), new FilmTable(Seq(released, namesake).map(_.copy(releaseCountries = None)), normalizer),
      normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(0.5))).decisionOf(banner.key)
    val withDates = IdentityResolver.resolve(Seq(banner), new FilmTable(Seq(released, namesake), normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(0.5)))
      .decisionOf(banner.key)
    thePoint {
      withClue(withDates.render)((withDates.film, withDates.render.contains("vetoed")) shouldBe ((vetoFree.film, false)))
    }
  }

  it should "still leave a broadcast's bare listing off the old film its title-linked sibling's season denies" in {
    val films  = samsonFilms
    val season = samsonSeason
    val bare   = samsonBare
    // On the case's own weights, where the sibling's season denies the film: the class must not undo that.
    val r = IdentityResolver.resolve(season +: bare, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withTopHitClass(0.5, weights)))
    (season +: bare).foreach(l => withClue(l.title)(r.decisionOf(l.key).film should not be Some(29993)))
    r.violations shouldBe 0
  }

  "A listing's own match" should "outweigh a title-linked sibling that denies the film only by the probability cut" in {
    // UK, "Fallen Angels by Noel Coward" (×95 UK, ×360 US, 91%): the 2026 recording by its screen director, Annette
    // Jolles, and its runtime, withdrawn because the "Fallen Angels by Noël Coward" spelling (×194), crediting only the
    // stage director Scott Ellis and billing 15 minutes more, denies the film — by the cannot-link probability cut alone,
    // no rule. A denial by a rule ("Samson i Dalila"'s season, above) still withdraws it.
    val films  = Seq(F(11220, "Fallen Angels", 1995, "Wong Kar Wai", 99, popularity = 20), F(1702350, "Fallen Angels", 2026, "Annette Jolles", 95, popularity = 1),
      F(1437981, "Coward", 2026, "Lukas Dhont", 117, popularity = 15))
    val noel   = Seq(Multikino, Helios, KinoApollo).map(v => listing(v, "Fallen Angels by Noel Coward", director = Some("Scott Ellis"), runtime = Some(95))
      .copy(directors = Seq("Scott Ellis", "Annette Jolles"), originalTitle = Some("Fallen Angels By Noël Coward")))
    val accent = Seq(KinoMuza, Rialto, KinoPalacowe).map(listing(_, "Fallen Angels by Noël Coward", director = Some("Scott Ellis"), runtime = Some(110)))
    val bare   = Seq(KinoMikro, KinoOaza).map(listing(_, "Fallen Angels", director = Some("Wong Kar Wai"), runtime = Some(98)))
    val r      = shipped(noel ++ accent ++ bare, films)
    noel.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1702350))))
    accent.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film should not be Some(11220)))
  }

  "A local title TMDB carries no translation of" should "take the film IMDb lists under that title" in {
    // PL "Camino dla opornych" (×14 venues, ~20 listings) is IMDb's Polish title of tt39814688, TMDB's "Compostelle"
    // (2026), which TMDB knows only in French and English: its search for the Polish title finds nothing, and IMDb's
    // suggestion reached the record under a title the listing does not carry, so no rule took it.
    val compostelle = F(1404604, "Compostelle", 2026, "Ben Eyrich", 98, popularity = 2, imdbTitles = Seq("Santiago: The Camino Therapy", "Camino dla opornych"))
    val ls = Seq(listing(KinoMuza, "Camino dla opornych"), listing(Rialto, "Camino dla opornych | CHKF"), listing(Helios, "Camino dla opornych", runtime = Some(97)))
    val r  = shipped(ls, Seq(compostelle, F(197704, "Santiago", 1956, "Gordon Douglas", 93, popularity = 5)))
    ls.foreach(l => withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(1404604))))
  }

  it should "not take it beside a record carrying the title, a year the title dates, a numbered set, or a stage work" in {
    // PL "Renoir": IMDb lists Bourdos's 2012 film as "Renoir", and TMDB carries Hayakawa's 2025 "Renoir" too — the
    // listing's own namesake stands beside it. "Miłość 2024" dates another year than Haneke's 2012 "Miłość";
    // "Bolek i Lolek – zestaw IV" numbers a set of cartoons; "… – Così fan tutte" names the opera the Met relays.
    def taken(l: Listing, films: Seq[F]) = shipped(Seq(l), films).decisionOf(l.key).film
    val bourdos  = F(76180, "Renoir", 2012, "Gilles Bourdos", 111, popularity = 3, searched = false, imdbTitles = Seq("Renoir"))
    taken(listing(KinoMuza, "Renoir"), Seq(bourdos, F(1286773, "Renoir", 2025, "Chie Hayakawa", 122, popularity = 2))) should not be Some(76180)
    val amour    = F(86837, "Amour", 2012, "Michael Haneke", 127, popularity = 8, searched = false, imdbTitles = Seq("Miłość"))
    taken(listing(KinoMuza, "Miłość 2024"), Seq(amour)) shouldBe None
    val bolek    = F(1167324, "Bolek and Lolek", 1936, "Henryk Szaro", 80, popularity = 1, searched = false, imdbTitles = Seq("Bolek i Lolek"))
    taken(listing(KinoMuza, "Bolek i Lolek - zestaw IV"), Seq(bolek)) shouldBe None
    // PL "Afrykanska Przygoda 3D IMAX" [2007] {Ben Stassen} stays Stassen's film, not the 1954 one IMDb also calls so.
    val stassen  = F(435263, "African Adventure: Safari in the Okavango 3D", 2007, "Ben Stassen", 40, popularity = 1)
    val old1954  = F(250001, "African Adventure", 1954, "Robert Ruark", 70, popularity = 1, searched = false, imdbTitles = Seq("Afrykanska Przygoda"))
    taken(listing(KinoMuza, "Afrykanska Przygoda 3D IMAX", Some(2007), Some("Ben Stassen")), Seq(stassen, old1954)) should not be Some(250001)
    val brass    = F(29380, "Così fan tutte", 1992, "Tinto Brass", 95, popularity = 4, searched = false, imdbTitles = Seq("Così fan tutte"))
    thePoint {
      taken(listing(KinoMuza, "ReTransmisje Met: Na żywo w HD - Così fan tutte"), Seq(brass)) shouldBe None
    }
  }

  it should "take it through another title the listing is searched by names several films on IMDb" in {
    // PL Helios's "Camino dla opornych - KNT" publishes the original title "Santiago", which IMDb lists a dozen films
    // under: that title names none of them, and is no namesake of the listing's own title. The plain listing beside it
    // takes Compostelle; Helios's is not Gordon Douglas's 1956 "Santiago" its original names.
    val compostelle = F(1404604, "Compostelle", 2026, "Ben Eyrich", 98, popularity = 2, alternatives = Seq("Santiago: The Camino Therapy"),
      imdbTitles = Seq("Camino dla opornych"))
    val santiagos   = Seq(F(197704, "Santiago", 1956, "Gordon Douglas", 118, popularity = 5, imdbTitles = Seq("Santiago")),
      F(86324, "Santiago", 2007, "Somebody", 131, popularity = 1, imdbTitles = Seq("Santiago")))
    // (its learned "KNT" decoration off, which this case's listing does not carry)
    val helios = listing(Helios, "Camino dla opornych", runtime = Some(98)).copy(originalTitle = Some("Santiago"))
    val plain  = listing(KinoMuza, "Camino dla opornych")
    def film(l: Listing) = shipped(Seq(l), compostelle +: santiagos).decisionOf(l.key).film
    film(plain) shouldBe Some(TmdbId(1404604))
    film(helios) should not be Some(197704)
  }

  it should "leave a title IMDb lists two films under to what else the listing publishes" in {
    // PL "Lalka": IMDb lists Has's 1968 film and Kawalski's 2026 one under it; a listing publishing nothing else is
    // neither by the title alone.
    val films = Seq(F(81315, "The Doll", 1968, "Wojciech Has", 159, popularity = 3, searched = false, imdbTitles = Seq("Lalka")),
      F(1321666, "The Doll", 2026, "Maciej Kawalski", 162, popularity = 3, searched = false, imdbTitles = Seq("Lalka")))
    val bare  = listing(KinoMuza, "Lalka")
    shipped(Seq(bare), films).decisionOf(bare.key).film shouldBe None
    val dated = listing(Rialto, "Lalka", Some(2026), Some("Maciej Kawalski"))
    thePoint {
      shipped(Seq(dated), films).decisionOf(dated.key).film shouldBe Some(TmdbId(1321666))
    }
  }

  "A runtime no film runs" should "be read as unpublished, not as a fact against the film" in {
    // DE Filmtheater Bleicherode: "flüstern & SCHREIEN" [1989] {Dieter Schumann}, 6000 minutes — the 1988 film by its
    // director and year, vetoed by the learned `runtime.delta >= 81`.
    val film = F(149841, "flüstern & SCHREIEN", 1988, "Dieter Schumann", 117, popularity = 1)
    val l    = listing(KinoMuza, "flüstern & SCHREIEN", Some(1989), Some("Dieter Schumann"), runtime = Some(6000))
    val r    = shipped(Seq(l), Seq(film))
    withClue(r.decisionOf(l.key).render)(r.decisionOf(l.key).film shouldBe Some(TmdbId(149841)))
  }

  "Curation pins" should "override the evidence: a pinned film, a denied one, and a pinned group" in {
    def pin(ls: Seq[Listing], claim: PinClaim) = Pin(ls.map(_.key), claim, "spec", "test", java.time.Instant.EPOCH)
    val films = Seq(F(1, "Opętanie", 1981, "Andrzej Żuławski", 124), F(2, "Opętanie", 1973, "Someone Else", 90))
    val bare  = listing(Multikino, "Opętanie | klasyka w 4k")
    val dated = listing(Helios, "Opętanie", Some(1981), Some("Andrzej Żuławski"))
    val other = listing(KinoMuza, "Possession")
    def withPins(ps: Pin*) = IdentityResolver.resolve(Seq(bare, dated, other), new FilmTable(films, normalizer), normalizer, ResolveInputs.of(ps).copy(calibration = weights))

    val none = withPins()
    none.decisionOf(dated.key).film shouldBe Some(TmdbId(1))
    together(none, dated, other) shouldBe false

    // Pinned AGAINST what its siblings' evidence would give it.
    val isFilm = withPins(pin(Seq(bare), PinClaim.IsFilm(TmdbId(2))))
    isFilm.decisionOf(bare.key).film shouldBe Some(TmdbId(2))
    isFilm.decisionOf(bare.key).basis shouldBe ResolverDecision.Basis.Pinned
    isFilm.decisionOf(bare.key).confidence shouldBe 1.0
    together(isFilm, bare, dated) shouldBe false

    val never = withPins(pin(Seq(dated), PinClaim.NeverFilm(TmdbId(1))))
    never.decisionOf(dated.key).film should not be Some(1)

    val same = withPins(pin(Seq(dated, other), PinClaim.SameFilm))
    thePoint {
      together(same, dated, other) shouldBe true
      same.violations shouldBe 0
    }
  }

  "Learned cannot-links" should "veto by the artefact's rules, and never on missing evidence" in {
    val rule = IdentityCalibration.CannotLinkRule("director in {different} AND year.distance >= 6", "listing-film",
      Seq(IdentityCalibration.Condition("director", in = Seq("different")), IdentityCalibration.Condition("year.distance", atLeast = Some(6))),
      falseVetoRate = 0.001, support = 100)
    val withRule = weights.copy(cannotLinks = Seq(rule))
    val films = Seq(F(1, "Samson i Dalila", 1949, "Cecil B. DeMille", 131, 50))
    val met   = listing(Multikino, "Samson i Dalila", Some(2026), Some("Darko Tresnjak"))
    val bare  = listing(Helios, "Samson i Dalila")
    val r = IdentityResolver.resolve(Seq(met, bare), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withRule))
    r.decisionOf(met.key).film should not be Some(1)
    r.decisionOf(met.key).basis shouldBe ResolverDecision.Basis.Vetoed
    // The bare listing publishes neither a year nor a director: nothing to veto on.
    val alone = IdentityResolver.resolve(Seq(bare), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = withRule))
    alone.edges.filterNot(_.must) shouldBe empty
    val bareMeasures = IdentityMeasures.listingFilm(MeasuredListing("Samson i Dalila"),
      Film("Samson i Dalila", year = Some(1949), directors = Some(Seq("Cecil B. DeMille"))), None, 0, 0)
    thePoint {
      LearnedCannotLinks.learned(withRule, "listing-film", bareMeasures, probability = 0.5) shouldBe None
    }
  }

  // ── editions and cuts: a title plus a qualifier ────────────────────────────────────────

  /** What a title search for a qualifier returns: records billing it beside other works, as
   *  TMDB's "Director's Cut" and "The Final Cut" searches did (recording 36224654409). */
  private val directorsCuts = Seq(F(355536, "Director's Cut", 2016, "Adam Rifkin", 91, 2.3), F(1291247, "Director's Cut", 2024, "Someone", 88, 1.6),
    F(1255761, "Chocolate - Director's Cut", 2008, "Prachya Pinkaew", 110, 1.0), F(526535, "The Great War: Director's Cut", 2013, "Other", 100, 0.7),
    F(572544, "The Promise (Director's Cut)", 2016, "Terry George", 133, 0.7))
  private val finalCuts = Seq(F(11099, "The Final Cut", 2004, "Omar Naim", 95, 5.2), F(2442, "The Final Cut", 1995, "Roger Christian", 99, 2.8),
    F(92476, "Pink Floyd: The Final Cut", 1983, "Willie Christie", 19, 1.7), F(469940, "Mantrap – Straw Dogs: The Final Cut", 2003, "Other", 30, 1.8))

  "A title plus a cut" should "never take a record titled only its cut" in {
    // US, Landmark Nuart's "Dark City: Director's Cut", no fact published: the new resolver took
    // "Director's Cut" (2016). Records bill "Director's Cut" after many works, as the
    // listing does — the cut is its qualifier, and a record of the qualifier alone names nothing.
    val films = directorsCuts ++ Seq(F(2666, "Dark City", 1998, "Alex Proyas", 100, 13.3), F(36331, "Dark City", 1950, "William Dieterle", 98, 2.7))
    val cut   = listing(Rialto, "Dark City: Director's Cut")
    val r = resolve(Seq(cut), films)
    withClue(r.decisionOf(cut.key).render) {
      r.decisionOf(cut.key).film should not be Some(355536)
      r.decisionOf(cut.key).film should not be Some(1291247)
    }
    // "Michael Mann's Manhunter: The Final Cut" (US, Alamo) took Omar Naim's "The Final Cut" (2004).
    val manhunter = Seq(F(11454, "Manhunter", 1986, "Michael Mann", 120, 0.4), F(100279, "Manhunter", 1974, "Walter Grauman", 74, 2.3))
    val mann = listing(Rialto, "Michael Mann's Manhunter: The Final Cut")
    val m = resolve(Seq(mann), finalCuts ++ manhunter)
    thePoint {
      withClue(m.decisionOf(mann.key).render) {
        Set(Some(11099), Some(2442)) should not contain m.decisionOf(mann.key).film
      }
    }
  }

  it should "leave a listing of the qualifier's own title its film" in {
    // The same records: a listing titled "Director's Cut" alone, with its year, is the 2016 film.
    val films = directorsCuts :+ F(2666, "Dark City", 1998, "Alex Proyas", 100, 13.3)
    val bare  = listing(Rialto, "Director's Cut", Some(2016), Some("Adam Rifkin"))
    resolve(Seq(bare), films).decisionOf(bare.key).film shouldBe Some(TmdbId(355536))
  }

  "A title plus a qualifier" should "take the edition's record when TMDB files one, and the work beside it keeps the work" in {
    // UK, 42 Picturehouse listings of "Radiohead X Nosferatu: A Symphony of Horror", crediting
    // Murnau and his 94 minutes: the new resolver took Murnau's 1922 record, which the title names
    // only through its alternative title "Nosferatu: A Symphony of Horror". TMDB files the event as
    // its own record, crediting its maker — the listing's facts are the work's, which the edition
    // carries; the whole title names the edition.
    val films = Seq(
      F(653, "Nosferatu", 1922, "F. W. Murnau", 94, 9.2, Seq("Nosferatu: A Symphony of Horror", "Nosferatu the Vampire")),
      F(1489665, "Radiohead X Nosferatu: A Symphony of Horror", 2025, "Josh Frank", 90, 1.3),
      F(394151, "Nosferatu: A Symphony of Horror", 2023, "David Lee Fisher", 92, 2.4),
      F(426063, "Nosferatu", 2024, "Robert Eggers", 132, 40))
    val events = Seq(Multikino, Helios, KinoApollo).map(listing(_, "Radiohead X Nosferatu: A Symphony of Horror", None, Some("F.W. Murnau"), Some(94)))
    val work   = listing(KinoMuza, "Nosferatu (1922)", None, Some("F.W. Murnau"))
    // The production calibration: its director veto is what denied the edition's record.
    val r = IdentityResolver.resolve(events :+ work, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, (events :+ work))) {
      events.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1489665)))
      r.decisionOf(work.key).film shouldBe Some(TmdbId(653))
    }
    r.violations shouldBe 0
  }

  it should "take an edition only IMDb's id reaches, over a work that names it only as an alternative title" in {
    // US, three Flicks venues' "Caligula: The Ultimate Cut", crediting Tinto Brass and 157 minutes
    // (recording 36224654409). TMDB's search for the title returns only the 1979 "Caligula", whose
    // record files "Caligula: The Ultimate Cut" among its alternative titles; the re-cut's own
    // record (2024, 178 minutes, crediting nobody) is reached only by the IMDb id IMDb lists under
    // the title. The whole title is the re-cut's own; the work's facts, which the edition carries,
    // chose the work.
    val films = Seq(
      F(9453, "Caligula", 1979, "Tinto Brass", 156, 10.2, Seq("Io, Caligola", "Caligula: The Ultimate Cut", "Calígula")),
      F(1774981, "Caligula: The Ultimate Cut", 2024, "", 178, 0.23, searched = false))
    val cut = Seq(Multikino, Helios, KinoApollo).map(listing(_, "Caligula: The Ultimate Cut", None, Some("Tinto Brass"), Some(157)))
    val r = shipped(cut, films)
    withClue(rendered(r, cut)) {
      cut.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1774981)))
    }
    // The work's own title keeps the work: "Caligula" names the 1979 record as its own.
    val work = listing(KinoMuza, "Caligula", None, Some("Tinto Brass"), Some(156))
    shipped(Seq(work), films).decisionOf(work.key).film shouldBe Some(TmdbId(9453))
    // A record carrying the work's alternative title that credits ANOTHER person is a remake, not
    // an edition: Murnau's listing under his film's alternative title is not David Lee Fisher's.
    val nosferatu = Seq(F(653, "Nosferatu", 1922, "F. W. Murnau", 94, 9.2, Seq("Nosferatu: A Symphony of Horror")),
      F(394151, "Nosferatu: A Symphony of Horror", 2023, "David Lee Fisher", 92, 2.4))
    val murnau = listing(KinoMuza, "Nosferatu: A Symphony of Horror", None, Some("F.W. Murnau"), Some(94))
    val m = shipped(Seq(murnau), nosferatu).decisionOf(murnau.key)
    thePoint {
      withClue(m.render)(m.film shouldBe Some(TmdbId(653)))
    }
  }

  it should "never take a namesake for an edition by a title the listing does not bill it by" in {
    // PL, Kino MDK's "LAWA", stated 1989 and Konwicki (Verify scrape recording #113, recording 49180713205): its
    // director's rule took Konwicki's 1989 "Lawa: Opowieść o „Dziadach” Adama Mickiewicza", which TMDB also files as
    // "Lava"; the edition swap then took the 2008 "Lawa!" (Sean Dwyer's "Lava Storm") because its ORIGINAL title runs
    // "Lava" on with a qualifier. The listing names that record only by its Polish "Lawa!", which is no edition of the
    // work: a record is the work's edition only by the title the listing bills it by.
    val films = Seq(
      F(377689, "Lawa: Opowieść o \"Dziadach\" Adama Mickiewicza", 1989, "Tadeusz Konwicki", 129, 1.0,
        Seq("Lava", "A Tale of Adam Mickiewicz's 'Forefathers' Eve'", "Forefathers")),
      F(32896, "Lawa!", 2008, "Sean Dwyer", 92, 2.0, Seq("Magma - Lava Storm", "Tempête de lave"), original = Some("Lava Storm")),
      F(1076607, "Lawa", 2023, "Someone Else", 80, 3.0))
    val konwicki = listing(KinoMuza, "LAWA", Some(1989), Some("Tadeusz Konwicki"))
    val r = shipped(Seq(konwicki), films).decisionOf(konwicki.key)
    withClue(r.render)(r.film should not be Some(32896))
  }

  it should "leave a sequel, a subtitle and a banner their own films" in {
    // A later record carrying the work's title is an edition only to a listing that names IT whole
    // and the work only by a piece: "Dune" names Dune whole; "Dune: Part Two" names its own record.
    val dune = Seq(F(438631, "Dune", 2021, "Denis Villeneuve", 155, 60), F(693134, "Dune: Part Two", 2024, "Denis Villeneuve", 166, 80),
      F(841, "Dune", 1984, "David Lynch", 137, 20))
    val first  = listing(Multikino, "Dune", Some(2021), Some("Denis Villeneuve"))
    val second = listing(Helios, "Dune: Part Two", Some(2024), Some("Denis Villeneuve"))
    val r = resolve(Seq(first, second), dune)
    r.decisionOf(first.key).film shouldBe Some(TmdbId(438631))
    r.decisionOf(second.key).film shouldBe Some(TmdbId(693134))
    // A programme banner beside a work TMDB files one cut of: records bill the work beside one
    // piece, a coincidence, never a qualifier — the work's record still names it.
    val darko = Seq(F(141, "Donnie Darko", 2001, "Richard Kelly", 113, 20), F(9999, "Donnie Darko: Director's Cut", 2004, "Richard Kelly", 133, 2))
    val banners = Seq(listing(KinoMuza, "Throwback: Donnie Darko", None, Some("Richard Kelly"), Some(113)),
      listing(KinoMuza, "Throwback: Dark City"), listing(KinoMuza, "Throwback: Heat"))
    val t = resolve(banners, darko ++ directorsCuts :+ F(2666, "Dark City", 1998, "Alex Proyas", 100, 13.3))
    thePoint {
      t.decisionOf(banners.head.key).film shouldBe Some(TmdbId(141))
    }
  }

  it should "leave a work its record under a banner when the records bill it on the other side" in {
    // PL, four venues' "Tani wtorek: OBCY" and UK Cineworld's "Cineworld 30: The Dark Knight" lost
    // their film when records billing the work beside its sequels made the work read as a qualifier.
    // The records bill it BEFORE its sequels; the listing bills it after its banner.
    val films = Seq(F(1429348, "Obcy", 2025, "Zuzanna Grajcewska", 90, 3), F(126889, "Obcy: Przymierze", 2017, "Ridley Scott", 122, 30),
      F(945961, "Obcy: Romulus", 2024, "Fede Alvarez", 119, 60), F(348, "Obcy - 8. pasażer Nostromo", 1979, "Ridley Scott", 117, 50))
    val bannered = listing(KinoMuza, "Tani wtorek: Obcy", Some(2025), Some("Zuzanna Grajcewska"))
    val r = IdentityResolver.resolve(Seq(bannered), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(r.decisionOf(bannered.key).render) { r.decisionOf(bannered.key).film shouldBe Some(TmdbId(1429348)) }
  }

  "A spelling whose original title reaches its OWN film" should
    "still join the plain listings that share its search form" in {
    // PL, main 5424e7874 lost 40 "Pieśni lasu" listings: the plain ones carry no fact and their
    // Polish title is not the record's, so they took the film only through Kinoteka's decorated
    // "Pieśni lasu | Pokaz z kompozycją zapachową od Alba1913", which publishes the original title
    // "Whispers in the Woods". The festival rule dropped their same-search-form link: it read the
    // spelling's OWN segment "Pieśni lasu" — sanitised, without spaces — as another listing's title
    // sharing no word with the form, and its original title's own film as a film named beside it.
    val films = Seq(F(1309373, "Le Chant des forêts", 2025, "Vincent Munier", 95, 3.0, alternatives = Seq("Whispers in the Woods")))
    def scraped(venue: Cinema, title: String) =
      listing(venue, title).copy(cleanTitle = services.movies.ScrapeListing.cleanTitle(venue, title, normalizer)._1)
    // Its clean title keeps the banner; only its SEARCH form is "Pieśni lasu", as the plain ones'.
    val decorated = listing(Kinoteka, "Pieśni lasu | Pokaz z kompozycją zapachową od Alba1913", None, Some("Vincent Munier"), Some(94))
      .copy(originalTitle = Some("Whispers in the Woods"))
    // One plain venue credits the director, as Kino IKM does; the others publish only the title.
    val plain = scraped(StacjaFalenica, "Pieśni lasu").copy(directors = Seq("Vincent Munier")) +:
      Seq(KinoMikro, KinoCytadela).map(scraped(_, "Pieśni lasu"))
    val all = decorated +: plain
    val r = IdentityResolver.resolve(all, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, all)) {
      r.decisionOf(decorated.key).film shouldBe Some(TmdbId(1309373))
      plain.foreach(l => r.decisionOf(l.key).film shouldBe Some(TmdbId(1309373)))
    }
  }

  "A festival's spellings chained through one another's segments" should
    "never put two films in one cluster, though no key relates the films' own listings" in {
    // PL recording run 36321731194: Kino Oaza lists a festival's films as "\"<title>\" - film,
    // V FESTIWAL WAPI 2026". Its title rules leave "film, V FESTIWAL WAPI 2026" as the clean title
    // of two of them, which is a segment of every other spelling (tier 4), while each spelling's
    // quoted segment is the plain listings' title of its own film (tier 4). The plain "Ścieżki
    // życia" and the plain "Kumotry" share no block key, so no cannot-link was drawn between them:
    // through the festival's spellings the solver joined three films' listings into one cluster
    // and the resolve failed its own invariant.
    val films = Seq(F(1127625, "The Salt Path", 2025, "Marianne Elliott", 116, 8),
      F(1454157, "Kumotry", 2025, "Emilia Śniegoska", 70, 2),
      F(1646671, "Niesamowite przygody skarpetek 3. Ale kosmos!", 2026, "Elżbieta Wąsik", 55, 1))
    def scraped(venue: Cinema, title: String, director: Option[String] = None, runtime: Option[Int] = None, year: Option[Int] = None) =
      listing(venue, title, year, director, runtime).copy(cleanTitle = services.movies.ScrapeListing.cleanTitle(venue, title, normalizer)._1)
    val plain = Seq(
      scraped(StacjaFalenica, "Ścieżki życia", Some("Marianne Elliot"), Some(116)),
      scraped(KinoDKFRumcajs, "Ścieżki życia", Some("Marianne Elliott")),
      scraped(StacjaFalenica, "Kumotry", Some("Emilia Śniegoska"), Some(70)),
      scraped(KinoMikro, "Kumotry"),
      scraped(KinoCytadela, "Niesamowite przygody skarpetek 3. Ale kosmos!", Some("Elżbieta Wąsik"), Some(55), Some(2026)))
    val festival = Seq("\" Kicia Kocia w podróży \" - film, V FESTIWAL WAPI 2026", "\" ŚCIEŻKI ŻYCIA\" - film, V FESTIWAL WAPI 2026",
      "\"Bałtyk\"- film, V FESTIWAL WAPI 2026", "\"CIEMNA STRONA MOUNT EVEREST\" - film. V FESTIWAL WAPI 2026",
      "\"Kumotry\" - film, V FESTIWAL WAPI 2026", "\"Niesamowite przygody skarpetek 3. Ale kosmos!\" - film, V FESTIWAL WAPI 2026")
      .map(scraped(KinoOaza, _))
    val all = plain ++ festival
    val r = IdentityResolver.resolve(all, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, all)) {
      r.decisionOf(plain(0).key).film shouldBe Some(TmdbId(1127625))
      r.decisionOf(plain(2).key).film shouldBe Some(TmdbId(1454157))
      r.decisionOf(plain(4).key).film shouldBe Some(TmdbId(1646671))
      // Each spelling takes its own film or none: the festival's shared suffix names no film.
      festival.map(l => r.decisionOf(l.key).film).zip(Seq(None, Some(1127625), None, None, Some(1454157), Some(1646671)))
        .foreach { case (took, own) => Seq(None, own) should contain(took) }
    }
    r.violations shouldBe 0
  }

  "A focused listing's candidates" should "be reported as its family scored them, the one its facts deny marked" in {
    val films = Seq(F(1, "Lalka", 2026, "Maciej Kawalski", 120), F(2, "Lalka", 1968, "Wojciech Jerzy Has", 159))
    val focused = listing(Multikino, "Lalka", year = Some(2026), director = Some("Maciej Kawalski"))
    val other   = listing(Helios, "Kurier")
    val report  = NodeCandidates.of(Seq(focused, other), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned.copy(calibration = weights))(_ == focused)
    report.map(_.label) shouldBe Seq("'Lalka' [2026] {Maciej Kawalski} ×1")
    val candidates = report.head.candidates
    thePoint {
      candidates.map(_.tmdbId) shouldBe Seq(TmdbId(1), TmdbId(2))
      candidates.head.denied shouldBe false
      candidates.last.denied shouldBe true
      candidates.last.render should include ("DENIED")
      // …and why: which of the listing's evidence rules it out.
      candidates.last.denial shouldBe Some("Learned(listing-film probability below the cannot-link cut)")
      candidates.last.render should include ("DENIED (Learned(listing-film probability below the cannot-link cut))")
    }
  }

  "A programme's banner" should "not chain its films into one family, while a film's own title still joins its spellings" in {
    // UK "Coraline - Sensory Friendly Screening" and "Verity - Sensory Friendly Screening" were one
    // family by their shared banner; PL's biggest family (~75% of the corpus) was glued the same way.
    val films     = Seq(F(14836, "Coraline", 2009, "Henry Selick", 100), F(1283515, "Verity", 2026, "Michael Showalter", 110))
    val coraline  = listing(Helios, "Coraline - Sensory Friendly Screening")
    val verity    = listing(Helios, "Verity - Sensory Friendly Screening")
    val plain     = listing(Multikino, "Coraline", Some(2009), Some("Henry Selick"))
    val r = resolve(Seq(coraline, verity, plain), films)
    r.familyOf(coraline.key) should not be r.familyOf(verity.key)
    r.familyOf(coraline.key) shouldBe r.familyOf(plain.key)
  }

  "A title's segments" should "be family keys when they are a work, and not when they are a banner beside a work" in {
    // UK "Coraline - Sensory Friendly Screening": its other piece is a listing's whole title, so the
    // banner is no key. "RBO Cinema Season 2026-27: Così fan tutte": no piece is anyone's whole title,
    // so the work stays a key — the RBO's season-free "Royal Ballet and Opera: Così fan tutte" reaches
    // its record, and the Met's same-work listings stay beside it to be kept apart, only through it.
    def keys(title: String, wholes: Set[String], banners: Set[String] = Set.empty) = {
      val l = listing(Helios, title)
      TitleLinks.titleKeys(new EvidenceNode(Evidence.of(l, None, TitleDecorations.None), Seq(l)), normalizer, PinConstraints(Nil),
        wholes.map(normalizer.sanitize), banners.map(normalizer.sanitize))
    }
    val sensory = keys("Coraline - Sensory Friendly Screening", Set("Coraline"))
    sensory should contain ("t:" + normalizer.sanitize("Coraline"))
    sensory should not contain ("t:" + normalizer.sanitize("Sensory Friendly Screening"))
    keys("RBO Cinema Season 2026-27: Così fan tutte", Set.empty) should contain ("t:" + normalizer.sanitize("Così fan tutte"))
    // A piece carried by many titles and nobody's whole title is a banner, even with no work beside it.
    keys("Młode Horyzonty: Pieśni lasu", Set.empty, banners = Set("Młode Horyzonty")) should not contain ("t:" + normalizer.sanitize("Młode Horyzonty"))
    // Format and label pieces beside the listing's OWN title are no keys: PL's largest family meshed
    // ~4k listings through "2D DUB", "AF", "KNT", "napisy", "15+" beside each film's own title.
    // Cleaned, the listing's own title is the work beside those labels, as the normaliser strips them.
    val raw   = listing(Helios, "Spider-Man. Całkiem nowy dzień - 2D DUB - KNT")
    val clean = raw.copy(cleanTitle = "Spider-Man. Całkiem nowy dzień", title = "Spider-Man. Całkiem nowy dzień")
    val labelled = TitleLinks.titleKeys(new EvidenceNode(Evidence.of(clean, None, TitleDecorations.None), Seq(clean)), normalizer,
      PinConstraints(Nil), _ => false, _ => false)
    labelled should not contain ("t:" + normalizer.sanitize("2D DUB"))
    labelled should not contain ("t:" + normalizer.sanitize("KNT"))
    // ...also when the normaliser drops the label itself, so the published title normalises to the
    // cleaned one: Kino na Boku's "Lalka | PREMIERA" and "Luna i rozgadana świnka | PREMIERA" welded
    // Lalka's and Luna's families through "PREMIERA" (carried by 7 titles, under the banner spread).
    val premiere = listing(Helios, "Lalka | PREMIERA").copy(cleanTitle = "Lalka", title = "Lalka")
    TitleLinks.titleKeys(new EvidenceNode(Evidence.of(premiere, None, TitleDecorations.None), Seq(premiere)), normalizer,
      PinConstraints(Nil), _ => false, _ => false) should not contain ("t:" + normalizer.sanitize("PREMIERA"))
    // ...and beside the title's SEARCH FORM, when a label sticks to the film's piece so that neither
    // piece is anyone's whole title: Nasze Kino's "Gorzkie święta / napisy - Nasze Kino" kept its
    // venue as the work, and the venue welded Obcy, Róża, Vincent and Almodóvar into one PL family.
    val venueSuffixed = keys("Gorzkie święta / napisy - Nasze Kino", Set.empty)
    venueSuffixed should not contain ("t:" + normalizer.sanitize("Nasze Kino"))
    venueSuffixed should contain ("q:" + normalizer.searchQuery("Gorzkie święta / napisy - Nasze Kino"))
    // An event's banner beside its film is dropped, the film kept: the screening IS the film.
    val event = keys("Dzień Dziecka Księdza Jana Kaczkowskiego: Luna i rozgadana świnka",
      Set("Dzień Dziecka Księdza Jana Kaczkowskiego", "Luna i rozgadana świnka"))
    event should contain ("t:" + normalizer.sanitize("Luna i rozgadana świnka"))
    // A title naming two WORKS other listings carry whole — a double bill — welds their families: it
    // is neither one film, so neither work is its key (PL's largest family meshed ~4k listings so).
    val double = keys("Tedi i magiczna lampa + Luna i rozgadana świnka", Set("Tedi i magiczna lampa", "Luna i rozgadana świnka"))
    thePoint {
      double should not contain ("t:" + normalizer.sanitize("Tedi i magiczna lampa"))
      double should not contain ("t:" + normalizer.sanitize("Luna i rozgadana świnka"))
    }
  }

  "A listing's explanation" should "say why it has each family key, why a piece is no key, how it joined its family and what it decided" in {
    val films    = Seq(F(14836, "Coraline", 2009, "Henry Selick", 100), F(1283515, "Verity", 2026, "Michael Showalter", 110))
    val sensory  = listing(Helios, "Coraline - Sensory Friendly Screening")
    val verity   = listing(Helios, "Verity - Sensory Friendly Screening")
    val plain    = listing(Multikino, "Coraline", Some(2009), Some("Henry Selick"))
    val plainToo = listing(KinoMuza, "Coraline", Some(2009), Some("Henry Selick"))
    val told = ListingExplanation.of(Seq(sensory, verity, plain, plainToo), new FilmTable(films, normalizer), normalizer, weights)(Set(sensory.key)).head
    val coraline = "t:" + normalizer.sanitize("Coraline")
    told.keys.toMap.get(coraline) shouldBe Some("a piece of its title that a listing carries whole")
    told.dropped.map(_._1) should contain ("'Sensory Friendly Screening'")
    told.dropped.toMap.apply("'Sensory Friendly Screening'") should include ("banner beside the work")
    told.chain should not be empty
    (told.keys.map(_._1) should contain (told.chain.head._1)) // the first link is one of its own keys
    thePoint {
      told.render.mkString("\n") should include ("in this family by:")
    }
  }

  "The explanation of a family's heaviest node" should "say it is the family's own, read under the resolver's own defaults" in {
    val films = Seq(F(14836, "Coraline", 2009, "Henry Selick", 100))
    val plain = listing(Multikino, "Coraline", Some(2009), Some("Henry Selick"))
    val told  = ListingExplanation.of(Seq(plain), new FilmTable(films, normalizer), normalizer)(Set(plain.key)).head
    told.chain shouldBe empty
    told.render should (contain ("  the family's heaviest node itself") and not contain "  in this family by:")
    told.candidates.map(_.tmdbId) shouldBe Seq(TmdbId(14836))
    told.render.head should startWith ("listing in node")
  }

  "A family's anatomy" should "name the key that glues it and the piece it leaves without that key" in {
    val films   = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 162))
    val plain   = listing(Helios, "Lalka", Some(2026), Some("Maciej Kawalski"))
    val premier = listing(Multikino, "Oficjalna premiera: Lalka")
    val stages  = ResolveStages.over(Seq(plain, premier), new FilmTable(films, normalizer), normalizer, weights, PinConstraints.None, TitleDecorations.resolver)
    val anatomy = LargestFamilies.largest(stages)(1).head
    anatomy.listings shouldBe 2
    anatomy.nodes shouldBe 2
    val glue = "t:" + normalizer.sanitize("Lalka")
    thePoint {
      anatomy.keys should contain (glue -> 2)
      anatomy.withoutKey.toMap.get(glue) shouldBe Some(2) // the film's id key still holds them together
    }
  }

  it should "rank the largest family first, and print each connector's shared title keys with their spread" in {
    val films   = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 162), F(2, "Diuna", 2021, "Denis Villeneuve", 155))
    val plain   = listing(Helios, "Lalka", Some(2026), Some("Maciej Kawalski"))
    val premier = listing(Multikino, "Oficjalna premiera: Lalka")
    val lone    = listing(KinoMuza, "Diuna", Some(2021), Some("Denis Villeneuve"))
    val stages  = ResolveStages.over(Seq(lone, plain, premier), new FilmTable(films, normalizer), normalizer, weights, PinConstraints.None, TitleDecorations.resolver)

    val anatomies = LargestFamilies.largest(stages)(2)

    anatomies.map(_.listings) shouldBe Seq(2, 1)
    thePoint {
      anatomies.head.connectors.flatMap(_._2).distinct shouldBe Seq("id:1321666", "q:Lalka", "t:lalka(spread 1, whole)")
    }
  }

  it should "print a connector's title key that is no listing's whole title with its spread alone" in {
    val films   = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 162))
    val premier = listing(Multikino, "Oficjalna premiera: Lalka")
    val hit     = listing(Helios, "Kinowy hit: Lalka")
    val stages  = ResolveStages.over(Seq(premier, hit), new FilmTable(films, normalizer), normalizer, weights, PinConstraints.None, TitleDecorations.resolver)

    val shared = LargestFamilies.largest(stages)(1).head.connectors.flatMap(_._2).distinct

    shared should contain ("t:lalka(spread 2)")
  }

  /** The resolve of Leona's listings, each taking her film. */
  private def leonasTaken(): Resolution = {
    val r = shipped(leonasListings, Seq(leonasInstinto))
    leonasListings.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1651192)))
    r
  }

  // Scoring a listing against its family's pool is the resolve's dominant cost (PL's 127-node
  // "Lalka" family): a family a round of `Families.grow` left unchanged keeps its scores, and a
  // cluster voting and the decisions both pool is pooled once.
  "A resolve" should "score each node once when the next round leaves its family as it was" in {
    val r = leonasTaken()
    r.scorings shouldBe r.nodes + r.decisions.size
  }

  it should "pool a cluster once for its vote and its decision" in {
    val films = Seq(F(1651192, "Leonas, el instinto más salvaje", 2026, "Juan Manuel Cotelo", 94, 2))
    val l = listing(Multikino, "Leonas", None, Some("Juan Manuel Cotelo"))
    val r = shipped(Seq(l), films)
    r.decisionOf(l.key).film shouldBe None
    r.scorings shouldBe r.nodes + r.decisions.size
  }

  // A title relation reads only the listing's titles, so the venues billing one title — and a cluster read
  // under its lead's titles — share each pool film's relation instead of reading it per node.
  it should "relate a title the family's venues share to each pool film once" in {
    val r = leonasTaken()
    r.scorings should be > 1
    r.titleRelations shouldBe 1
  }

  "Two spellings of one title crediting different people" should "stay together when both credits name the one film" in {
    // PL "Vincent. Legenda oceanu" {Reza Memari} beside {Pavel Hrubos; Steven Majaury}: a co-director TMDB does not
    // credit. Every whole-corpus cluster crediting two different people is one film (§20.10: a house, a conductor or
    // choreographer, a lecturer, a co-director) — different credits alone are no cannot-link.
    val films = Seq(F(677558, "Vincent. Legenda oceanu", 2026, "Reza Memari", 91, 5))
    val memari = listing(Multikino, "Vincent. Legenda oceanu", None, Some("Reza Memari"), Some(91))
    val hrubos = listing(Helios, "Vincent. Legenda oceanu", None, Some("Pavel Hrubos"), Some(91))
    val r = shipped(Seq(memari, hrubos), films)
    withClue(r.decisionOf(memari.key).render)(together(r, memari, hrubos) shouldBe true)
  }

  // TMDB keeps ONE record of a film and its editions and re-releases, dating each as a release of it: "Apocalypse Now",
  // 28, is 1979 and 147 minutes, and its release_dates hold GB's 2019 "Final Cut" and 2001 "Redux" (recorded 2026-10-06,
  // /3/movie/28?language=en-GB&append_to_response=credits,release_dates).
  private lazy val apocalypseReleases =
    TmdbReleaseDates.releases((play.api.libs.json.Json.parse(java.nio.file.Files.readString(
      java.nio.file.Paths.get("test/resources/fixtures/tmdb/movie_28_gb.json"))) \ "release_dates").as[services.identity.measures.TmdbFilmRecordWire.ReleaseDates])

  "A listing of an edition" should "take its film's one record through the edition's release, however much longer it runs" in {
    // Prince Charles (Flicks) bills "Apocalypse Now" in 2019, Coppola, 183 minutes: the 2019 Final Cut. The model denied 28 by
    // "Learned(runtime.delta >= 7 AND year.distance >= 4)" — 2019 read against 1979 alone, 183 against 147.
    val films = Seq(F(28, "Apocalypse Now", 1979, "Francis Ford Coppola", 147, 30.0, releases = Some(apocalypseReleases)))
    val finalCut = listing(models.UkRoster("PrinceCharlesLondon"), "Apocalypse Now", Some(2019), Some("Francis Ford Coppola"), Some(183))
    val r = shipped(Seq(finalCut), films)
    withClue(r.decisionOf(finalCut.key).render)(r.decisionOf(finalCut.key).film shouldBe Some(TmdbId(28)))
  }

  it should "take its film's record when its title bills the edition and runs longer than every runtime TMDB states" in {
    // TMDB holds no record of "The Return of the King"'s extended edition: 122 states the 201-minute theatrical cut.
    val films = Seq(F(122, "The Lord of the Rings: The Return of the King", 2003, "Peter Jackson", 201, 40.0))
    val extended = listing(models.UkRoster("PrinceCharlesLondon"), "The Lord of the Rings: The Return of the King (Extended Edition)", Some(2003),
      Some("Peter Jackson"), Some(263))
    val r = shipped(Seq(extended), films)
    withClue(r.decisionOf(extended.key).render)(r.decisionOf(extended.key).film shouldBe Some(TmdbId(122)))
  }

  "A remake" should "stay apart from the original, though the original was re-released the year the remake came out" in {
    // Argento's 1977 "Suspiria", re-released in GB in 2018 — the year of Guadagnino's remake.
    val films = Seq(
      F(11906, "Suspiria", 1977, "Dario Argento", 98, 20.0, releases = Some("GB1977-GB2018-IT1977-")),
      F(361292, "Suspiria", 2018, "Luca Guadagnino", 152, 25.0, releases = Some("GB2018-IT2018-US2018-")))
    val remake   = listing(models.UkRoster("PrinceCharlesLondon"), "Suspiria", Some(2018), Some("Luca Guadagnino"), Some(152))
    val undated  = listing(models.UkRoster("PrinceCharlesLondon"), "Suspiria", Some(2018), None, Some(152))
    val original = listing(models.UkRoster("PrinceCharlesLondon"), "Suspiria", Some(1977), Some("Dario Argento"), Some(98))
    val r = shipped(Seq(remake, undated, original), films)
    withClue(rendered(r, Seq(remake, undated, original))) {
      r.decisionOf(remake.key).film shouldBe Some(TmdbId(361292))
      r.decisionOf(undated.key).film shouldBe Some(TmdbId(361292))
      r.decisionOf(original.key).film shouldBe Some(TmdbId(11906))
    }
  }

  // DE "Karla", recording 38196151886: Cineamo links eleven venues' bare "Karla" [99′] to TMDB 9695, the 2006 US film whose
  // 99 minutes it copies; Filmstarts' entry 1000023315, kinoheld's page and Cineamo's own other entry (1480424m) state
  // the 2025 film's year and director. Records as TMDB holds them (popularity ranks 9695 first, as its search did).
  private val karlaFilms = Seq(F(9695, "Karla", 2006, "Joel Bender", 99, 2.102), F(1480424, "Karla", 2025, "Christina Tournatzés", 104, 1.7239))
  private def fed(l: Listing, source: String, id: String) = l.copy(catalogueIds = Seq(CatalogueId(source, id)))
  private def karlaStated(venue: Cinema) = listing(venue, "Karla", Some(2025), Some("Christina Tournatzés"), Some(104))
  private val cineamoKarla = Seq(KinoMikro, KinoOaza, KinoPalacowe).map(v => fed(listing(v, "Karla", runtime = Some(99)), "cineamo", "9695m"))

  "A feed's TMDB link the title's other sources contradict" should "be overruled, its copied facts set aside" in {
    val others = Seq(KinoMuza, Helios, Multikino).map(v => fed(karlaStated(v), "webedia", "1000023315")) ++
      Seq(karlaStated(KinoApollo).copy(page = Some("https://www.kinoheld.de/film/karla-68660bfe987df")),
        fed(listing(KinoBulgarska, "Karla", Some(2025)), "cineamo", "1480424m"))
    val r = shipped(cineamoKarla ++ others, karlaFilms)
    val linked = r.decisionOf(cineamoKarla.head.key)
    withClue(rendered(r, (cineamoKarla ++ others))) {
      (cineamoKarla ++ others).map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1480424)))
      linked.explanation.exists(line => line.contains("cineamo 9695m links 9695, overruled") && line.contains("back 1480424")) shouldBe true
    }
  }

  // DE "Lauras Stern", recording 42332112286: Cineamo links three venues' bare "Lauras Stern" [77′] to the 2004 film (12697m)
  // [2004 bound] and Universum-City Karlsruhe's [75′] to the 2021 one (903746m), its own facts telling the two apart. The
  // title alone joined Universum to the others and handed it the 2004 film; two operators' picks are two films.
  "Two venues a TMDB-keyed feed links to two namesakes" should "keep apart, each its own link's film" in {
    val films   = Seq(F(12697, "Lauras Stern", 2004, "Piet De Rycker", 77, 2.4, original = Some("Laura's Star")),
      F(903746, "Lauras Stern", 2021, "Joya Thome", 77, 2.6, original = Some("Laura's Star")))
    def laura(venue: Cinema, runtime: Int, upper: Option[Int], id: String) =
      fed(listing(venue, "Lauras Stern", runtime = Some(runtime)).copy(originalTitle = Some("Laura's Star"), yearUpperBound = upper), "cineamo", id)
    val older   = Seq(KinoMikro, KinoOaza, KinoPalacowe).map(laura(_, 77, Some(2004), "12697m"))
    val newer   = laura(KinoMuza, 75, None, "903746m")
    val r       = shipped(older :+ newer, films)
    withClue(rendered(r, (older :+ newer))) {
      r.decisionOf(newer.key).film should not be Some(12697)
      older.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(12697)))
    }
  }

  // DE "Eternity", prod-latest 41265286306 (2026-11-01): Cineamo links the bare "Eternity" [2025] of the venues screening
  // Susanne Regina Meures' 2026 film (Florentina Holzinger's glacier piece) to David Freyne's 2025 romcom (1259102m, its
  // year copied); Zazie's and kinoheld's entries credit Meures and date it 2026, overruling the link. Caligari's kinoheld
  // listing of Freyne's film [2025] {David Freyne} left its board and is KEPT (ListingRetention) while "Eternity" is billed:
  // kept facts keep a film's details alive, never pull a present listing onto the film its overruled link names.
  private val (eternityFilms, meuresEternity) = (Eternities.films, Eternities.ofMeures)
  private val cineamoEternity = Seq(KinoMikro, KinoOaza, KinoPalacowe, Kinoteka).map(v => fed(listing(v, "Eternity", Some(2025)), "cineamo", "1259102m"))
  private val keptFreyne = ListingRetention.kept(
    listing(KinoBulgarska, "Eternity", Some(2025), Some("David Freyne"), Some(114)).copy(page = Some("https://www.kinoheld.de/film/eternity")))

  "A kept listing" should "never join a present listing whose feed link the title's present sources overrule toward another film" in {
    val all = cineamoEternity ++ meuresEternity :+ keptFreyne
    val r   = shipped(all, eternityFilms)
    withClue(rendered(r, all)) {
      cineamoEternity.map(l => r.decisionOf(l.key).film).distinct.foreach(film => Seq(None, Some(1769681)) should contain(film))
      r.decisionOf(keptFreyne.key).film shouldBe Some(TmdbId(1259102))                  // its own facts kept alive, on its own film
      meuresEternity.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1769681)))
    }
  }

  it should "stand while a single source contradicts it" in {
    // one entry stating another film is one claim against another: two films, each named once (DE "Kohlhiesels Töchter")
    val other = fed(karlaStated(KinoMuza), "webedia", "1000023315")
    val r = shipped(cineamoKarla :+ other, karlaFilms)
    withClue(r.decisionOf(cineamoKarla.head.key).render) {
      r.decisionOf(cineamoKarla.head.key).film shouldBe Some(TmdbId(9695))
      r.decisionOf(cineamoKarla.head.key).explanation.exists(_.contains("overruled")) shouldBe false
    }
  }

  // DE Neues Regina's "CHARLIE UND DIE SCHOKOLADENFABRIK (1971)", which Cineamo links to Stuart's 1971 film (252m): the
  // venue brackets the linked film's year, a dated claim the namesake's sources (Burton's 2005, every other venue) do not
  // overrule. Astor Grand Cinema's bare "Arabeske", which Cineamo links to Bensmaïl's 2026 "The Arab" (1001315m), dates it
  // 2026 only by the feed's copy: no claim of the venue's, so the title's own film, Donen's 1966 "Arabeske", still overrules.
  private val charlieFilms = Seq(F(118, "Charlie und die Schokoladenfabrik", 2005, "Tim Burton", 115, 30.0),
    F(252, "Charlie und die Schokoladenfabrik", 1971, "Mel Stuart", 100, 8.0, original = Some("Willy Wonka & the Chocolate Factory")))
  private def charlieOf2005(venue: Cinema) = listing(venue, "Charlie und die Schokoladenfabrik", Some(2005), Some("Tim Burton"), Some(115))

  "A feed's TMDB link the venue dates by its film's year" should "stand against the sources backing a namesake" in {
    val linked = fed(listing(KinoMikro, "CHARLIE UND DIE SCHOKOLADENFABRIK (1971)"), "cineamo", "252m")
    val others = Seq(KinoMuza, Helios, Multikino).map(v => fed(charlieOf2005(v), "webedia", "1000000118")) ++
      Seq(charlieOf2005(KinoApollo).copy(page = Some("https://www.kinoheld.de/film/charlie-und-die-schokoladenfabrik-118")),
        fed(charlieOf2005(KinoBulgarska), "cineamo", "118m"))
    val r = shipped(linked +: others, charlieFilms)
    withClue(rendered(r, linked +: others)) {
      r.decisionOf(linked.key).film shouldBe Some(TmdbId(252))
      others.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(118)))
    }
  }

  it should "not count a year the feed copied from its own film, current release or not" in {
    val films  = Seq(F(23030, "Arabeske", 1966, "Stanley Donen", 101, 6.0, original = Some("Arabesque")),
      F(1001315, "العربي", 2026, "Malek Bensmaïl", 106, 1.5, alternatives = Seq("The Arab")))
    val linked = fed(listing(KinoMikro, "Arabeske", Some(2026)), "cineamo", "1001315m")
      .copy(originalTitle = Some("The Arab"), screenings = ScreeningDays.of(Seq(java.time.LocalDate.of(2027, 4, 25))))
    val d = shipped(Seq(linked), films).decisionOf(linked.key)
    withClue(d.render) {
      d.film shouldBe Some(TmdbId(23030))
      d.explanation.exists(line => line.contains("cineamo 1001315m links 1001315, overruled")) shouldBe true
    }
  }

  // DE Werkstattkino's "CAMOUFLAGE", recording 573 with Gröben-Lichtspiele's Cineamo entry of the 2026 film away (the
  // drift replay of convergence #2473, seed 2): Cineamo links it to the 2001 comedy (56085m), copying its original title;
  // Filmstarts' one entry 1000049621 dates Gibalenko's film 2026 and credits him at three venues the month it opens
  private val october           = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 10, 22)))
  private val camouflageFilms   = Seq(F(56085, "Camouflage - Alles nur Tarnung", 2001, "James Keach", 98, 2.3807, original = Some("Camouflage")),
    F(1735950, "Камуфляж", 2026, "Mykyta Gibalenko", 107, 5.7422, alternatives = Seq("Camouflage")))
  private def linkedCamouflage(billed: Listing) = fed(billed, "cineamo", "56085m").copy(originalTitle = Some("Camouflage"), screenings = october)
  private def filmstartsCamouflage(year: Int) = Seq(KinoMuza, Helios, Multikino).map(v =>
    fed(listing(v, "Camouflage", Some(year), Some("Mykyta Gibalenko"), Some(107)), "webedia", "1000049621").copy(screenings = october))

  it should "be overruled by a single source billing a current release at more venues than the link, against an older film" in {
    val linked = linkedCamouflage(listing(KinoMikro, "CAMOUFLAGE"))
    val others = filmstartsCamouflage(2026)
    val r = shipped(linked +: others, camouflageFilms)
    withClue(rendered(r, (linked +: others))) {
      (linked +: others).map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1735950)))
      r.decisionOf(linked.key).explanation.exists(line => line.contains("cineamo 56085m links 56085, overruled") && line.contains("a current release")) shouldBe true
    }
  }

  it should "stand against a single source billing an older film, however many venues bill it" in {
    // the same single source billing a film of no current year names one film against another (DE "Kohlhiesels Töchter")
    val films  = camouflageFilms.map(f => if f.id == 1735950 then f.copy(year = 2014) else f)
    val linked = linkedCamouflage(listing(KinoMikro, "CAMOUFLAGE"))
    val r = shipped(linked +: filmstartsCamouflage(2014), films)
    withClue(r.decisionOf(linked.key).render)(r.decisionOf(linked.key).explanation.exists(_.contains("overruled")) shouldBe false)
  }

  it should "stand against a single source where the listing dates the linked film, or names the release only as a piece" in {
    // DE Melodie's one-night "Spider-Man" [2002], linked to Raimi's film, is no 2026 "Spider-Man: Brand New Day"; Babylon's
    // "Nosferatu Live mit Babylon Orchester Berlin", linked to Herzog's 1979 film, no 2025 "Nosferatu" (recording 573)
    Seq(listing(KinoMikro, "CAMOUFLAGE", Some(2001)), listing(KinoMikro, "CAMOUFLAGE Live mit Kinoorchester")).foreach { billed =>
      val linked = linkedCamouflage(billed)
      val r = shipped(linked +: filmstartsCamouflage(2026), camouflageFilms)
      withClue(r.decisionOf(linked.key).render)(r.decisionOf(linked.key).explanation.exists(_.contains("overruled")) shouldBe false)
    }
  }

  it should "stand where the title names the linked film whole and the others' film only as one of its pieces" in {
    // DE Metropolis Kino's "KIRSCHBLÜTEN - HANAMI" [121′] ("Cherry Blossoms"), prod 2026-10-22: Cineamo links Dörrie's 2008
    // film (6461m), its whole title; the title-segment join set it beside venues billing Denise Fernandes's "Hanami", and
    // their backing of the film its piece "HANAMI" names overruled the link — it took the 2025 "Hanami"
    val films = Seq(F(6461, "Kirschblüten - Hanami", 2008, "Doris Dörrie", 121, 3.1, alternatives = Seq("Cherry Blossoms")),
      F(1315405, "Hanami", 2025, "Denise Fernandes", 100, 1.2))
    val linked = fed(listing(KinoMikro, "KIRSCHBLÜTEN - HANAMI", runtime = Some(121)).copy(originalTitle = Some("Cherry Blossoms")), "cineamo", "6461m")
    val others = Seq(KinoMuza, Helios, Multikino).map(v => listing(v, "Hanami", Some(2024), Some("Denise Fernandes"), Some(100)))
    val r = shipped(linked +: others, films)
    withClue(rendered(r, (linked +: others))) {
      r.decisionOf(linked.key).film shouldBe Some(TmdbId(6461))
      r.decisionOf(linked.key).explanation.exists(_.contains("overruled")) shouldBe false
      others.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1315405)))
    }
  }

  it should "be overruled though its copied year agrees with the film it links at every venue the feed lists" in {
    // DE "Momo": Cineamo's 2265m at four venues copies the 1986 film's year — four copies of one claim, which back
    // nothing beside it; Filmstarts' 314264 and kinoheld's page state Ditter's 2025 film.
    val films  = Seq(F(2265, "Momo", 1986, "Johannes Schaaf", 101, 2.3504), F(1175842, "Momo", 2025, "Christian Ditter", 91, 3.9229))
    val linked = Seq(KinoMikro, KinoOaza, KinoPalacowe, Kinoteka).map(v => fed(listing(v, "Momo", Some(1986)), "cineamo", "2265m"))
    val others = Seq(KinoMuza, Helios).map(v => fed(listing(v, "Momo", Some(2025), Some("Christian Ditter"), Some(92)), "webedia", "314264")) :+
      listing(Multikino, "Momo", Some(2024), Some("Christian Ditter"), Some(92)).copy(page = Some("https://www.kinoheld.de/film/momo-66b05703e2f2d"))
    val r = shipped(linked ++ others, films)
    withClue(rendered(r, (linked ++ others)))(
      (linked ++ others).map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1175842))))
  }

  it should "leave no pull toward a namesake whose facts the title's other sources contradict" in {
    // DE "Mira", recording 38351832400: Cineamo links 21 venues' bare "Mira"/"MIRA" to 1621242m, a record TMDB no longer
    // holds, copying its original title "Last Signal"; kinoheld's page ("MIRA" [2026] {Marie Limkilde} [85′], the German
    // release's year) and five venues' "Mira" [2025] {Marie Limkilde} [86′] state Limkilde's Danish film. The link was
    // overruled, yet the bare nodes pooled to 1630377, a 2026 Brazilian 16-minute short, at 86.0% — and "MIRA" took the
    // Russian 2022 "Mira" by IMDb's suggestion. Records as TMDB holds them, German titles, its release countries.
    val de     = models.Cinema.all.filter(c => models.City.forCinema(c).exists(_.country.language.getCountry == "DE")).take(17)
    val films  = Seq(F(1555986, "Mira", 2025, "Marie Limkilde", 85, 2.2076, releaseCountries = Some("DEDKEEKRNLTW")),
      F(1630377, "Mira", 2026, "Daniella Saba", 16, 2.4933, releaseCountries = Some("BRFR")),
      F(864101, "Last Signal", 2022, "Дмитрий Киселёв", 110, 5.608, alternatives = Seq("Mira", "Firefall", "12 Horas para el Fin del Mundo"),
        original = Some("Мира"), releaseCountries = Some("BRDOFRKRRUTWUS"), unindexed = Seq("Mira"), imdbTitles = Seq("Mira")),
      F(90503, "Mira", 1971, "Fons Rademakers", 95, 1.7029, releaseCountries = Some("BEFRNL")),
      F(1346478, "Mira", 2024, "Ορφέας Περετζής", 14, 0.9312, releaseCountries = Some("GR")),
      F(1175856, "Mira", 2023, "Eva Louise Hall", 12, 0.7484, releaseCountries = Some("CAJPUS")),
      F(646073, "Mira", 2016, "Lloyd Belcher", 42, 0.4074, releaseCountries = Some("US")),
      F(1537312, "Mira", 2025, "Sóllon Rodrigues", 0, 0.4504, releaseCountries = Some("BR"))).map(f => f.copy(suggested = f.id == 864101))
    val linked = de.take(10).zipWithIndex.map { case (v, i) =>
      fed(listing(v, if i < 5 then "MIRA" else "Mira"), "cineamo", "1621242m").copy(originalTitle = Some("Last Signal")) }
    val stated = de.slice(10, 12).map(v => listing(v, "MIRA", Some(2026), Some("Marie Limkilde"), Some(85))
      .copy(originalTitle = Some("Mira"), page = Some("https://www.kinoheld.de/film/mira"))) ++
      de.slice(12, 17).map(v => fed(listing(v, "Mira", Some(2025), Some("Marie Limkilde"), Some(86)), "webedia", "1000027463"))
    val r = shipped(linked ++ stated, films)
    withClue(rendered(r, (linked ++ stated)))(
      (linked ++ stated).map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1555986))))
    // the bare node's own reading: the 16-minute short is untaken — a short beside the feature its title names — or denied,
    // its 2026 no backing beside Limkilde's credit and 85 minutes; and the copied original title's search ranks nothing
    val bare = NodeCandidates.of(linked ++ stated, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)(linked.contains).flatMap(_.candidates)
    thePoint {
      withClue(bare.map(_.render).mkString("\n")) {
        bare.filter(_.tmdbId == TmdbId(1630377)).map(candidate => candidate.releasedBeside.isDefined || candidate.untaken.isDefined).distinct shouldBe Seq(true)
        bare.filter(_.tmdbId == TmdbId(864101)).map(_.searchRank).distinct shouldBe Seq(None)
      }
    }
  }

  // DE "Lieblingsmenschen" [2026], prod 2026-11-14: Cineamo links Hufnagel's 2026 release (1185542m), copying its
  // original title "Agnes & Amir"; the bare title names a 65-minute 2021 namesake exactly, and the link was overruled
  // (FeedLink.TitledRival) -- 95 listings at 68 venues took none, while Webedia's 213 at ~40 venues took the release.
  // The rule's origin, Yorck's "Jin-Roh - Die Wolfsbrigade" linked to the 2018 remake "Illang" (a slice case,
  // de-neues-off-jin-roh-die-wolfsbrigade), links an older film: overruled still, as the 2018 variant below; and
  // Bundesplatz-Studio's "Der Diplomat" [2025], linked to the 2025 Indian "The Diplomat", a current release its title
  // does not carry (the slice case de-bundesplatz-studio-der-diplomat).
  private val november = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 11, 19)))
  private def lieblingsmenschenFilms(year: Int) = Seq(F(1185542, "Lieblingsmenschen - Die außergewöhnliche Freundschaft von Agnes & Amir", year,
      "Helena Hufnagel", 108, 2.9, alternatives = Seq("Agnes & Amir")),
    F(788385, "Lieblingsmenschen", 2021, "Somebody Indie", 65, 0.3))
  private def linkedLieblingsmenschen(year: Int) = Seq(KinoMikro, KinoOaza, KinoPalacowe).map(v =>
    fed(listing(v, "Lieblingsmenschen", Some(year)), "cineamo", "1185542m").copy(originalTitle = Some("Agnes & Amir"), screenings = november))

  "A feed's TMDB link the venue's own title contradicts" should "be overruled where the title names another film exactly and the link an older one" in {
    val linked = linkedLieblingsmenschen(2018)
    val r = shipped(linked, lieblingsmenschenFilms(2018))
    withClue(rendered(r, linked))(
      r.decisionOf(linked.head.key).explanation.exists(_.contains("its title names 788385 exactly and 1185542 not at all")) shouldBe true)
  }

  it should "stand where it links a current release whose title carries the venue's, against an older namesake the title names" in {
    val linked = linkedLieblingsmenschen(2026)
    val r = shipped(linked, lieblingsmenschenFilms(2026))
    withClue(rendered(r, linked)) {
      r.decisionOf(linked.head.key).explanation.exists(_.contains("overruled")) shouldBe false
      linked.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1185542)))
    }
  }

  "A feed's TMDB link to one film" should "deny the listing a short its copied original title names" in {
    // DE "L`Estive" ×3, recording 38363428661: Cineamo links 1729636m, Lenoir's 2026 feature documentary, copying its
    // English title "Summer Meadow" — which TMDB's 3-minute 2024 short carries, with "L'Estive" among its other titles.
    // The short took all three by favoured-calibrated at 62.5%: the link's own copied title pulling another film.
    val films  = Seq(F(1279423, "Summer Meadow", 2024, "Ryland Bouchard", 3, 0.6, alternatives = Seq("L'Estive")),
      F(1729636, "L'estive", 2026, "Anne Lenoir", 0, 0.4, searched = false))
    val linked = Seq(KinoMikro, KinoOaza, KinoPalacowe).map(v =>
      fed(listing(v, "L`Estive"), "cineamo", "1729636m").copy(originalTitle = Some("Summer Meadow")))
    val r = shipped(linked, films)
    noneTake(r, linked, 1279423)
  }

  it should "deny no short the venue's own title names, the copied title being the one it bills" in {
    // DE Filmklubb's "UNSPOKEN", recording 38547714686: Cineamo links 68360m ("Unspoken", 2008) and copies the very title
    // the venue bills. Denied as the link's pull, the 2021 short "Unspoken" no longer held the take below the cut, and a
    // 2026 Chinese film TMDB titles "Unspoken" only among its others took it; the venue's page describes Lewandowski's 2024 film.
    val films  = Seq(F(946385, "Unspoken", 2021, "Someone Short", 12, 3.0), F(68360, "Unspoken", 2008, "Somebody", 95, 0.5),
      F(1273948, "以父亲之名", 2026, "Somebody Else", 100, 0.5, alternatives = Seq("Unspoken"), searched = false))
    val linked = Seq(fed(listing(KinoMikro, "UNSPOKEN"), "cineamo", "68360m").copy(originalTitle = Some("Unspoken")))
    val pool   = NodeCandidates.of(linked, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)(linked.contains).flatMap(_.candidates)
    withClue(pool.map(_.render).mkString("\n"))(pool.filter(_.tmdbId == TmdbId(946385)).flatMap(_.denial).filter(_.startsWith("a short, its feed")) shouldBe empty)
  }

  it should "deny the listing a film only the original title it copied names" in {
    // DE Mathäser's "Rodychi (UKRAJINA CINEMA)", recording 38363428661: Cineamo links 1658840m, Chereshnya's 2026
    // "Родичі", copying its English title "Kin" as the original; that title alone named Josh Baker's 2018 "Kin", which
    // took the listing by pooled evidence at 62.5%. The billed title names it not at all.
    val films  = Seq(F(425505, "Kin", 2018, "Josh Baker", 103, 12.0),
      F(1658840, "Rodychi – Verwandte", 2026, "Andrii Chereshnya", 90, 0.8, original = Some("Родичі"), alternatives = Seq("Kin")))
    val linked = Seq(KinoMikro, KinoOaza).map(v =>
      fed(listing(v, "Rodychi (UKRAJINA CINEMA)"), "cineamo", "1658840m").copy(originalTitle = Some("Kin")))
    val r = shipped(linked, films)
    noneTake(r, linked, 425505)
  }

  it should "leave the listing a film its copied title names in the year it states" in {
    // DE Kinorama Unna's "Tabaluga und Leo - Die Weihnachtsgeschichte" [2003]: Cineamo links 1486412m but copies the
    // 2003 film's year and title "Tabaluga & Leo - Der Weihnachtsfilm" — one film, two records
    val films  = Seq(F(68030, "Tabaluga - Der Weihnachtsfilm", 2003, "Beate Gerlach", 70, 3.0, alternatives = Seq("Tabaluga & Leo - Der Weihnachtsfilm")))
    val linked = Seq(KinoMikro, KinoOaza).map(v => fed(listing(v, "Tabaluga und Leo - Die Weihnachtsgeschichte", Some(2003)), "cineamo", "1486412m")
      .copy(originalTitle = Some("Tabaluga & Leo - Der Weihnachtsfilm")))
    val r = shipped(linked, films)
    withClue(rendered(r, linked))(
      linked.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(68030))))
  }

  "A bare title its credited siblings' facts give another record than the one carrying it" should "take the record their facts single out" in {
    // PL "Ktoś całkiem obcy", prod 2026-10-13: Kino Marzenie's [2026] {Brandt Andersen} [103′] and Kino Chatka Żaka's
    // programme listing [2024] [103′] are Andersen's "I Was a Stranger" (1193128), which TMDB titles in Arabic and
    // English only; Kino Seniora's bare "Ktoś całkiem obcy" at three venues and Kryterium's "DKF: …" took Foley's 2007
    // "Perfect Stranger", the one record carrying the Polish title, which every credited listing's year and director rule
    // out. Every cycle the projection wrote that split, a fresh card for 1193128 beside Kino Seniora's, and the agreement
    // stage's correction (Filmweb's programmes, a venue poster) then moved Seniora's to 1193128 and the fresh card was
    // retired by overlap: 63 re-matches from 10-09. IMDb suggests "I Was a Stranger" first for the Polish title, then "Perfect Stranger"; TMDB's search finds only the latter
    val films = Seq(F(1193128, "قضية الغرباء", 2025, "Brandt Andersen", 103, 3.7663, alternatives = Seq("The Strangers' Case", "The Passage"),
        releaseCountries = Some("ARBRCACZDEESFIFRGRGTIDKRNLPESESKUS"), releases = Some("DE2024-DE2026-FR2024-FR2026-US2025-US2026-"),
        searched = false, imdbTitles = Seq("Ktoś całkiem obcy")),
      F(7183, "Ktoś całkiem obcy", 2007, "James Foley", 109, 7.3552, original = Some("Perfect Stranger"),
        releaseCountries = Some("ATBRDEDKFRGBGRHUIEITKRNLPLPTROSKUS")))
    val credited = Seq(listing(KinoMuza, "KTOŚ CAŁKIEM OBCY", Some(2026), Some("Brandt Andersen"), Some(103)),
      listing(Helios, "Ktoś całkiem obcy", Some(2024), Some("Brandt Andersen"), Some(103)))
    val bare = Seq(KinoOaza, KinoMikro, KinoPalacowe).map(listing(_, "Ktoś całkiem obcy"))
    // Kryterium's "DKF: …" names the record only by a piece of its title, beside IMDb's suggestion: not decided here
    val club = listing(Kinoteka, "DKF: Ktoś całkiem obcy").copy(searchTitle = Some("Ktoś całkiem obcy"))
    val r = shipped(credited ++ bare :+ club, films)
    withClue(rendered(r, (credited ++ bare :+ club)))(
      (credited ++ bare).map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(1193128))))
  }

  "A stage house's relay of a work" should "not take a screen namesake of the work" in {
    // DE "Paris Opera Ballett: Romeo und Julia" ×2 took Zeffirelli's 1968 film by its pooled evidence at 50.7%, and
    // "RB&O Live: Tosca (Oper)" the 1976 film: TMDB holds no record of either relay.
    val films = Seq(F(6003, "Romeo und Julia", 1968, "Franco Zeffirelli", 138, 9.8967, alternatives = Seq("Romeo and Juliet")),
      F(91745, "Romeo und Julia", 2013, "Carlo Carlei", 118, 4.6407), F(144003, "Tosca", 1976, "Gianfranco De Bosio", 117, 2.5028))
    val relays = Seq(KinoMuza, Helios).map(listing(_, "Paris Opera Ballett: Romeo und Julia")) :+ listing(Multikino, "RB&O Live: Tosca (Oper)")
    val r = shipped(relays, films)
    withClue(rendered(r, relays))(relays.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(None))
  }

  it should "not withdraw a same-titled billing crediting the film's director from it, though an uncredited sibling's banner denies it" in {
    // UK red 629 (convergence takes-drift-2, seed 42, recording 573): Keswick Alhambra's "Scottish Ballet: These Violent
    // Delights" {Christopher Hampson, Oscar Sansom} [95′] took the 2026 record of the ballet by its own match until Kiln
    // Kilburn's same-titled billing, crediting nobody, arrived: its banner denies the record as a screen namesake of the
    // work, and that denial withdrew Keswick's own match, though the rule spares a billing that credits the film's director
    // (Denial.Kind.NotTheWork(creditOverrules)). The pair then voted together, Vetoed, and Keswick took the film back only
    // when a third billing's facts carried the pair: its take hung on the arrival order.
    val record   = Seq(F(1462368, "These Violent Delights", 2026, "Christopher Hampson", 70, 0.6))
    val credited = Seq(KinoMuza, Helios).map(listing(_, "Scottish Ballet: These Violent Delights", None, Some("Christopher Hampson"), Some(95)))
    val bare     = listing(Kinoteka, "Scottish Ballet: These Violent Delights")
    val r        = shipped(credited :+ bare, record)
    withClue(rendered(r, credited :+ bare))(films(r, credited) shouldBe Seq(Some(TmdbId(1462368))))
  }

  it should "still take nothing for its uncredited billings, the denial right for every one of them" in {
    // the guard: without a credit, every billing of the banner is a screen namesake of the work, alone or together
    val record = Seq(F(1462368, "These Violent Delights", 2026, "Christopher Hampson", 70, 0.6))
    val bare   = Seq(KinoMuza, Helios, Kinoteka).map(listing(_, "Scottish Ballet: These Violent Delights"))
    val timed  = listing(KinoApollo, "Scottish Ballet: These Violent Delights", None, None, Some(95))
    val r      = shipped(bare :+ timed, record)
    withClue(rendered(r, bare :+ timed))(films(r, bare :+ timed) shouldBe Seq(None))
  }

  it should "still take a record billing its house, and a film whose own title carries the word" in {
    val films = Seq(F(1702789, "RBO 2026/27: Romeo und Julia (The Royal Ballet)", 2027, "", 0, 0.5),
      F(6003, "Romeo und Julia", 1968, "Franco Zeffirelli", 138, 9.8967), F(9001, "Das Phantom der Oper", 2004, "Joel Schumacher", 143, 8.0))
    val relay   = listing(KinoMuza, "RBO 2026/27: Romeo und Julia (The Royal Ballet)", Some(2027))
    val phantom = listing(Helios, "Das Phantom der Oper", Some(2004), Some("Joel Schumacher"))
    val r = shipped(Seq(relay, phantom), films)
    withClue(Seq(relay, phantom).map(l => r.decisionOf(l.key).render).mkString("\n")) {
      r.decisionOf(relay.key).film shouldBe Some(TmdbId(1702789))
      r.decisionOf(phantom.key).film shouldBe Some(TmdbId(9001))
    }
  }

  // DE, recording 38196151886: TMDB's German records of Royal Ballet & Opera's 2026/27 season bill the house "RBO" and
  // the company after the work, their original titles the English "Royal Ballet & Opera 2026/27: …", and carry the
  // venues' own spellings ("RBO 26/27: …", "RBO Live 2026/27: …") beside them; the Met's Manon, Macbeth and Onegin as
  // TMDB holds them, and namesakes of the works. Cineamo feeds link each relay to its record.
  private def rboRecord(id: Int, german: String, english: String, year: Int, company: String, spellings: String*) =
    F(id, s"RBO 2026/27: $german (The Royal $company)", year, "", 180, 0.6, original = Some(s"Royal Ballet & Opera 2026/27: $english"),
      alternatives = Seq(s"RBO 26/27: $german (Royal $company)", s"RBO 26/27: $german (Royal $company) (Aufz.)") ++ spellings)
  private val relayRecords = Seq(
    rboRecord(1702782, "Schwanensee", "Swan Lake", 2027, "Ballet"),
    rboRecord(1702784, "Tosca", "Tosca", 2027, "Opera"),
    rboRecord(1702757, "Manon", "Manon", 2026, "Ballet"),
    // the banner "RBO Live" bills these works under records spelling it so, and is learned to be that house, not the
    // "RBO" the other records bill (the DE corpus: eleven works)
    rboRecord(1702769, "Götterdämmerung", "Götterdämmerung", 2027, "Opera", "RBO Live 2026/27: Götterdämmerung (Royal Opera)"),
    rboRecord(1702775, "Così fan tutte", "Così fan tutte", 2027, "Opera", "RBO Live 2026/27: Cosí fan tutte (Royal Opera)"),
    F(1703631, "The Metropolitan Opera 2026/27: Manon", 2027, "Laurent Pelly", 265, 1.2148, alternatives = Seq("MET Opera: Manon (2027)")),
    F(1703622, "The Metropolitan Opera 2026/27: Macbeth", 2026, "", 210, 1.3147),
    F(1479651, "MET Opera: Eugen Onegin", 2026, "Deborah Warner", 245, 1.4277, original = Some("The Metropolitan Opera: Eugene Onegin")),
    F(1487847, "Schwanensee", 2025, "Someone", 120, 1.8), F(132332, "Manon", 1949, "Henri-Georges Clouzot", 100, 9))
  private def relayed(venue: Cinema, title: String, year: Int, original: String, record: Int) =
    fed(listing(venue, title, Some(year)).copy(originalTitle = Some(original)), "cineamo", s"${record}m")
  private def rbo(venue: Cinema, title: String, year: Int, work: String, record: Int) =
    relayed(venue, title, year, s"Royal Ballet & Opera 2026/27: $work", record)
  private val schwanensee = Seq(rbo(KinoMuza, "RBO Live 2026/27: Schwanensee (Royal Ballet)", 2027, "Swan Lake", 1702782),
    rbo(Helios, "RBO LIVE 2026/27: SCHWANENSEE (ROYAL BALLET)", 2027, "Swan Lake", 1702782))
  private val tosca = Seq(rbo(KinoApollo, "RBO Live 2026/27: Tosca (Royal Opera)", 2027, "Tosca", 1702784))
  private val rboLive = Seq(rbo(KinoDKFRumcajs, "RBO Live 2026/27: Götterdämmerung (Royal Opera)", 2027, "Götterdämmerung", 1702769),
    rbo(Rialto, "RBO Live 2026/27: Cosí fan tutte (Royal Opera)", 2027, "Così fan tutte", 1702775))
  private val rboManon = Seq(rbo(KinoOaza, "RBO Live 2026/27: Manon (Royal Ballet)", 2026, "Manon", 1702757),
    rbo(KinoPalacowe, "RBO LIVE 2026/27: MANON (ROYAL BALLET)", 2026, "Manon", 1702757))
  private val metManon = Seq(KinoBulgarska, Kinoteka).map(relayed(_, "MET Opera: Manon (2027)", 2027, "The Metropolitan Opera 2026/27: Manon", 1703631))
  private def films(r: Resolution, ls: Seq[Listing]) = ls.map(l => r.decisionOf(l.key).film).distinct
  /** Every listing of `ls` took `film`, the resolution rendered in the failure. */
  private def allTake(r: Resolution, ls: Seq[Listing], film: Int) =
    withClue(rendered(r, ls))(ls.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(film))))

  /** No listing of `ls` took `film`, the resolution rendered in the failure. */
  private def noneTake(r: Resolution, ls: Seq[Listing], film: Int) =
    withClue(rendered(r, ls))(films(r, ls).filter(_.contains(TmdbId(film))) shouldBe empty)

  private def rendered(r: Resolution, ls: Seq[Listing]) = ls.map(l => r.decisionOf(l.key).render).distinct.mkString("\n")

  "A house's relay of a work" should "take its season's record of that work, never the house's record of another" in {
    // DE "RBO Live 2026/27: Schwanensee (Royal Ballet)" ×80 in its spellings took RBO's Tosca by pooled evidence, and
    // "RBO Live 2026/27: Tosca (Royal Opera)" ×26 none: each one's own record was denied as "another house's season
    // production", its banner "RBO Live" learned as a house the records' "RBO 26/27" was not
    val ls = schwanensee ++ tosca ++ rboLive
    val r  = shipped(ls, relayRecords)
    withClue(rendered(r, ls)) {
      films(r, schwanensee) shouldBe Seq(Some(TmdbId(1702782)))
      films(r, tosca) shouldBe Seq(Some(TmdbId(1702784)))
    }
  }

  it should "not take another house's record of its work" in {
    // DE "RBO Live 2026/27: Manon (Royal Ballet)" ×35 took the Met's Manon, its own house's record denied as above
    val ls = rboManon ++ metManon ++ rboLive
    val r  = shipped(ls, relayRecords)
    withClue(rendered(r, ls)) {
      films(r, rboManon).flatten should not contain 1703631
      films(r, metManon) shouldBe Seq(Some(TmdbId(1703631)))
    }
  }

  it should "not take a record of another work its credited director and running time are copied from" in {
    // DE Cinefactory's "MET Opera: Macbeth 2026" ×2 {Deborah Warner, Gary Halvorson} [245′], its original title "The
    // Metropolitan Opera: Eugene Onegin": kinoheld copied last season's Onegin into the Macbeth billing, which took Onegin
    val macbeth = Seq(KinoMuza, Helios).map(listing(_, "MET Opera: Macbeth 2026", None, Some("Deborah Warner"), Some(245)).copy(
      originalTitle = Some("The Metropolitan Opera: Eugene Onegin")))
    val r = shipped(macbeth, relayRecords)
    withClue(rendered(r, macbeth))(films(r, macbeth).flatten should not contain 1479651)
  }

  it should "take its season's record by the box office's short season, though a sibling's spelling leaves the record a banner of no house" in {
    // DE "RBO 26/27: Cosí fan tutte (Royal Opera)" ×28 and "RBO 26/27: Götterdämmerung (Royal Opera)" ×26, recording
    // 38363428661: read as season 2026 once "26/27" was a season, each was vetoed as "another house's season production"
    // of its own record and kept apart from its siblings. TMDB's records as it holds them, no alternative titles.
    val records = Seq(
      F(1702775, "RBO 2026/27: Così fan tutte (The Royal Opera)", 2027, "", 195, 0.5751, original = Some("Royal Ballet & Opera 2026/27: Così fan tutte")),
      F(1702769, "RBO 2026/27: Götterdämmerung (The Royal Opera)", 2027, "", 370, 0.5507, original = Some("Royal Ballet & Opera 2026/27: Götterdämmerung")),
      F(1755057, "Così fan tutte", 2021, "", 0, 1.2, original = Some("Mozart: Così fan tutte - Teatro alla Scala")))
    val de = models.Cinema.all.filter(c => models.City.forCinema(c).exists(_.country.language.getCountry == "DE")).take(20)
    def staged(english: String, titles: String*) = titles.zip(de).map { case (t, v) =>
      listing(v, t, Some(2027)).copy(originalTitle = Some(s"Royal Ballet & Opera 2026/27: $english")) }
    val cosi = staged("Così fan tutte", "RBO 26/27: Cosí fan tutte (Royal Opera)", "RBO 2026/27: Così fan tutte (The Royal Opera)",
      "Cosí fan tutte (Royal Opera)", "Cosí fan tutte ROYAL OPERA HOUSE", "RBO 26/27: Cosí fan tutte (Royal Opera) (Aufz.)",
      "RBO 2026/ 27: Cosí fan tutte (The Royal Opera)", "RBO Cosi fan tutte (Royal Opera)", "RBO Kino Saison 2026-27: Così Fan Tutte",
      "RBO Live 2026-27: The Royal Opera Cosi fan tutte", "Royal Ballet & Opera 2026/27: Così fan tutte (Royal Opera)",
      "The Royal Opera: Cosí fan tutte", "RBO Live 2026/27: Cosí fan tutte (Royal Opera)", "RBO LIVE 2026/27: COSÍ FAN TUTTE (ROYAL OPERA)",
      "Cosi fan tutte (RB+O 2026/27)")
    val gotter = staged("Götterdämmerung", "RBO 26/27: Götterdämmerung (Royal Opera)", "RBO 2026/27: Götterdämmerung (The Royal Opera)",
      "Götterdämmerung (Royal Opera)", "Götterdämmerung ROYAL OPERA HOUSE", "RBO 26/27: Götterdämmerung (Royal Opera) (Aufz.)",
      "RBO 2026/ 27: Götterdämmerung (The Royal Opera)", "RBO Goetterdaemmerung (Royal Opera)", "RBO Kino Saison 2026-27: Götterdämmerung",
      "RBO Live 2026-27: The Royal Opera Götterdämmerung", "Royal Ballet & Opera 2026/27: Götterdämmerung (Royal Opera)",
      "The Royal Opera: Götterdämmerung", "RBO Live 2026/27: Götterdämmerung (Royal Opera)", "RBO LIVE 2026/27: GÖTTERDÄMMERUNG (ROYAL OPERA)",
      "Götterdämmerung (RB+O Live 2026/27)", "Götterdämmerung")
    // every spelling but RB+O's, whose "RB O" banner no record's spelling names: the "RBO Live" banner's too, which the
    // "House" billing denied before as well
    def taken(ls: Seq[Listing]) = ls.filterNot(_.title.contains("RB+O"))
    val r = shipped(cosi ++ gotter, records)
    withClue(rendered(r, cosi ++ gotter)) {
      films(r, taken(cosi)) shouldBe Seq(Some(TmdbId(1702775)))
      films(r, taken(gotter)) shouldBe Seq(Some(TmdbId(1702769)))
    }
  }

  // UK venues as the scrape lists them: the title through the ingest's own cleaning (`Listing.of`), its certificate peeled
  private val ukVenues = models.Cinema.all.filter(c => models.City.forCinema(c).exists(_.country.language.getCountry == "GB")).take(24)
  private def scraped(venue: Cinema, raw: String, year: Option[Int] = None, director: Option[String] = None, runtime: Option[Int] = None,
                      days: Seq[java.time.LocalDate] = Seq(java.time.LocalDate.of(2099, 3, 1))) =
    Listing.of(venue, models.CinemaMovie(models.Movie(raw, runtimeMinutes = runtime, releaseYear = year), venue, None, None, None, Nil,
      director.toSeq, days.map(day => models.Showtime(day.atTime(18, 0), None))), normalizer)
  private def namesakes(title: String, ids: Int*) =
    ids.zipWithIndex.map { case (id, i) => F(id, title, 1970 + i * 7, s"Director $i", 90 + i, 1.8 - i * 0.05) }

  "A relay a box office bills with its certificate" should "take the record its uncertified siblings take" in {
    // UK "NT LIVE: Golden Boy (15)" ×10 and its "(15 tbc)", "- Cert 15" spellings, recording 38363428661: once the
    // certificate was peeled at ingest they were kept apart from "Golden Boy (NT Live)" {Sam Yates} and "National Theatre
    // Live: Golden Boy" by the learned listing-listing cut, and 1723978 was rejected. TMDB's record as it holds it (en-GB),
    // ranked eighth for "Golden Boy" behind its namesakes; nothing answers "NT Live: Golden Boy".
    val uk = ukVenues
    val records = F(1723978, "National Theatre Live: Golden Boy", 2026, "Sam Yates", 0, 1.0,
      alternatives = Seq("National Theatre at Home: Golden Boy", "Golden Boy")) +:
      namesakes("Golden Boy", 526031, 1143881, 267285, 621866, 43529, 891037, 1421071)
    val siblings = uk.take(6).map(scraped(_, "National Theatre Live: Golden Boy", director = Some("Sam Yates"), runtime = Some(180))) ++
      uk.slice(6, 12).map(scraped(_, "NT Live: Golden Boy", Some(2026), Some("Sam Yates"), Some(180))) ++
      Seq(scraped(uk(12), "Golden Boy (NT Live)", director = Some("Sam Yates"), runtime = Some(190)),
        scraped(uk(13), "National Theatre Live: Golden Boy", runtime = Some(150)), scraped(uk(14), "National Theatre Live: Golden Boy (15)", runtime = Some(180)))
    val certified = Seq(scraped(uk(15), "NT LIVE: Golden Boy (15)", runtime = Some(180)), scraped(uk(16), "NT Live: Golden Boy (15)", runtime = Some(180)),
      scraped(uk(17), "NT Live: Golden Boy (15 tbc)"), scraped(uk(18), "NT Live: Golden Boy - Cert 15"), scraped(uk(19), "NT Live: Golden Boy (15 TBC) (Gala)"),
      scraped(uk(20), "NT Live: Golden Boy"))
    val ls = siblings ++ certified
    val r  = shipped(ls, records)
    withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1723978))))
  }

  it should "take it beside a sibling billing another running time" in {
    // UK "NT Live: The Misanthrope (15)" [106′], recording 38363428661: kept apart from "National Theatre Live: The
    // Misanthrope" [120′] by the learned cut, it leaned to Bergman's 1974 film.
    val uk = ukVenues
    val records = F(1693710, "National Theatre Live: The Misanthrope", 2026, "Indhu Rubasingham", 105, 2.4015,
      alternatives = Seq("National Theatre at Home: The Misanthrope", "The Misanthrope")) +:
      namesakes("The Misanthrope", 262488, 680744, 511684, 449377, 274840, 905045)
    val siblings = uk.take(8).map(scraped(_, "NT Live: The Misanthrope", Some(2026), runtime = Some(106))) ++
      Seq(scraped(uk(8), "National Theatre Live: The Misanthrope", runtime = Some(120)), scraped(uk(9), "National Theatre Live: The Misanthrope"),
        scraped(uk(10), "National Theatre Live: The Misanthrope (15)"), scraped(uk(11), "NT Live: The Misanthrope - Cert 15"))
    val certified = Seq(scraped(uk(12), "NT Live: The Misanthrope (15)", runtime = Some(106)))
    val ls = siblings ++ certified
    val r  = shipped(ls, records)
    withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1693710))))
  }

  it should "take its house's record by its credited director when the venue bills the play in a language TMDB holds no title of" in {
    // PL Multikino's "NT Live: Mizantrop" {Indhu Rubasingham} [115'] ×15, screening 2 December 2026 (prod 2026-11-25:
    // BelowThreshold): TMDB holds the National Theatre's "The Misanthrope" in English only; her director search reaches
    // it beside her other National Theatre relays, and "Mizantrop" is TMDB's Polish title of Szifron's "To Catch a Killer"
    val pl = models.Cinema.all.filter(c => models.City.forCinema(c).exists(_.country.language.getCountry == "PL")).take(3)
    def nt(id: Int, title: String, year: Int, runtime: Int, released: java.time.LocalDate) =
      F(id, s"National Theatre Live: $title", year, "Indhu Rubasingham", runtime, 3.0,
        alternatives = Seq(s"National Theatre at Home: $title", title), released = Some(released), searched = false)
    val records = Seq(nt(1693710, "The Misanthrope", 2026, 105, java.time.LocalDate.of(2026, 9, 22)),
      nt(1759634, "The Jungle Book", 2027, 0, java.time.LocalDate.of(2027, 4, 1)),
      nt(1630593, "Bacchae", 2025, 109, java.time.LocalDate.of(2025, 9, 13)),
      F(605886, "Mizantrop", 2023, "Damián Szifron", 119, 12.0))
    val ls = pl.map(scraped(_, "NT Live: Mizantrop", director = Some("Indhu Rubasingham"), runtime = Some(115),
      days = Seq(java.time.LocalDate.of(2026, 12, 2))))
    val r  = shipped(ls, records)
    withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1693710))))
  }

  it should "take it billed as a screening with its running time" in {
    // UK Electric Palace Bridport's "Screening: NTL - Hay Fever (12A TBC) (160 mins TBC)" ×5 and "NTL: Hay Fever",
    // recording 38363428661: they leaned to the 1984 BBC "Hay Fever" once the certificate was peeled.
    val uk = ukVenues
    val records = Seq(F(1791571, "National Theatre Live: Hay Fever", 2027, "Emily Burns", 0, 0.9384),
      F(120573, "Hay Fever", 1984, "Cedric Messina", 91, 0.9388), F(65325, "Hay Fever", 2010, "Laura Luchetti", 100, 1.4381))
    val siblings = uk.take(6).map(scraped(_, "National Theatre Live: Hay Fever", director = Some("Emily Burns"), runtime = Some(160))) ++
      uk.slice(6, 12).map(scraped(_, "NT Live: Hay Fever", Some(2027), Some("Emily Burns"), Some(160))) ++
      Seq(scraped(uk(12), "National Theatre Live: Hay Fever (12A tbc)"), scraped(uk(13), "NT Live: Hay Fever (12A)", runtime = Some(160)))
    val screened = Seq(scraped(uk(14), "Screening: NTL - Hay Fever (12A TBC) (160 mins TBC)"), scraped(uk(15), "NTL: Hay Fever"),
      scraped(uk(16), "On Screen: National Theatre Live: Hay Fever (12A)", runtime = Some(160)))
    val ls = siblings ++ screened
    val r  = shipped(ls, records)
    withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1791571))))
  }

  it should "take no house's record from long before the season it screens in, billing no house in particular" in {
    // UK Film Theatre Leiston's "Ballet - Notre-Dame de Paris", recording 38666576506, screens on 14 March 2027 (the Paris
    // Opera's Dec 2025 recording): it took La Scala's 2013 record (790330, judged wrong) as its search's only result
    val uk      = ukVenues
    val leiston = Seq(scraped(uk(2), "Ballet - Notre-Dame de Paris", days = Seq(java.time.LocalDate.of(2027, 3, 14))))
    val scala   = Seq(F(790330, "La Scala Ballet: Notre-Dame de Paris", 2013, "Roland Petit", 0, 0.6,
      original = Some("Roland Petit: Notre-Dame de Paris (Teatro alla Scala)")))
    val l = shipped(leiston, scala)
    withClue(rendered(l, leiston))(films(l, leiston) shouldBe Seq(None))
    // a year of its own dates it by that record: an encore of it
    val dated = Seq(scraped(uk(3), "Ballet - Notre-Dame de Paris", year = Some(2013), days = Seq(java.time.LocalDate.of(2027, 3, 14))))
    val d = shipped(dated, scala)
    thePoint {
      withClue(rendered(d, dated))(films(d, dated) shouldBe Seq(Some(TmdbId(790330))))
    }
  }

  // TMDB's UK records of Puccini's "Tosca" as recording 38363428661 holds them (en-GB): Royal Ballet & Opera's 2025/26 and
  // 2026/27 relays of Oliver Mears's production (only the first credits him), the house's 2011 record under its former
  // name, and a namesake
  private val toscaRecords = Seq(
    F(1482356, "Royal Ballet & Opera 2025/26: Tosca", 2025, "Oliver Mears", 210, 0.9716, released = Some(java.time.LocalDate.of(2025, 10, 1))),
    F(1702784, "Royal Ballet & Opera 2026/27: Tosca", 2027, "", 0, 0.6206, released = Some(java.time.LocalDate.of(2027, 5, 5))),
    F(181442, "Royal Opera House: Tosca", 2011, "Jonathan Kent", 128, 1.2345, alternatives = Seq("Puccini: Tosca (Royal Opera House 2011)"),
      released = Some(java.time.LocalDate.of(2011, 7, 14))),
    F(654317, "Tosca", 2019, "Patrizia Carmine", 0, 0.773, released = Some(java.time.LocalDate.of(2019, 12, 7))))
  private val toscaDays = Seq(java.time.LocalDate.of(2027, 5, 5), java.time.LocalDate.of(2027, 5, 9))

  "A relay dated by its production's premiere" should "take the house's record of the season it screens in, and its siblings with it" in {
    // UK Aldeburgh's "The Royal Ballet: Romeo & Juliet" [2025] {Choreography: Kenneth MacMillan} [170′], recording
    // 38363428661, screens on 25 May 2027 — the day TMDB's "Royal Ballet & Opera 2026/27: Romeo and Juliet" airs. Its 2025
    // denied that record (title overlap, two years off) and, title-linked, withdrew it from Lighthouse Poole's, Pocklington's
    // and Durham's relays of the same broadcast. The year is the staging's, not the broadcast's: no season record of
    // 2025 airs in the 2026/27 season — but the 2021/22 season's record stays another season's.
    val uk = ukVenues
    val day = java.time.LocalDate.of(2027, 5, 25)
    val records = Seq(
      F(1702789, "Royal Ballet & Opera 2026/27: Romeo and Juliet", 2027, "", 0, 0.6367, released = Some(day)),
      F(875143, "The Royal Ballet: Romeo and Juliet (2021/22)", 2022, "", 170, 1.1855,
        alternatives = Seq("Royal Ballet 2021/22 Season Special Screening: Rom")),
      F(1451897, "The Royal Ballet: Romeo and Juliet", 2025, "Ross MacGibbon", 175, 1.2251, released = Some(java.time.LocalDate.of(2025, 3, 20))),
      F(476204, "Romeo and Juliet (Royal Ballet)", 2013, "Ross MacGibbon", 168, 1.2503, original = Some("The Royal Ballet: Romeo & Juliet"),
        released = Some(java.time.LocalDate.of(2013, 2, 25))),
      F(6003, "Romeo and Juliet", 1968, "Franco Zeffirelli", 138, 3.1),
      F(454, "Romeo + Juliet", 1996, "Baz Luhrmann", 120, 5.2))
    val aldeburgh = Seq(scraped(uk(0), "The Royal Ballet: Romeo & Juliet", Some(2025), Some("Choreography: Kenneth MacMillan"), Some(170), days = Seq(day)))
    val siblings = Seq(scraped(uk(1), "RBO: Romeo & Juliet - Cert TBC", days = Seq(day)),
      scraped(uk(1), "RBO: Romeo & Juliet (ENCORE) - Cert TBC", days = Seq(day.plusDays(6))),
      scraped(uk(2), "Royal Ballet & Opera: Romeo & Juliet", days = Seq(day)),
      scraped(uk(3), "The Royal Ballet: Romeo & Juliet", days = Seq(day)))
    val ls = aldeburgh ++ siblings
    val r  = shipped(ls, records)
    withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1702789))))
  }

  "A relay billed under its house's former name" should "take the house's record of the season it screens in" in {
    // UK Picture House Uckfield's "Tosca (ROH)" {Oliver Mears} [205′], recording 38363428661, screening 5 and 9 May 2027:
    // "ROH" read as a house the RBO's records were not, which denied them as another house's staging beside the house's
    // 2011 record. The Royal Opera House renamed itself Royal Ballet and Opera in 2024: one house, two names.
    val uk = ukVenues
    val roh = Seq(scraped(uk(0), "Tosca (ROH)", director = Some("Oliver Mears"), runtime = Some(205), days = toscaDays))
    val r = shipped(roh, toscaRecords)
    withClue(rendered(r, roh))(films(r, roh) shouldBe Seq(Some(TmdbId(1702784))))
  }

  "Two records of one broadcast" should "be one card: every listing takes the one dating its season, never the other" in {
    // TMDB holds the Royal Opera's 10 November 2026 "Carmen" twice, recording 38363428661: 1151422 under the house's
    // former name, crediting Michieletto, and 1702759 in the season's "Royal Ballet & Opera 2026/27" series. UK "Carmen
    // (ROH)" took the first while ~500 listings took the second: two cards of one broadcast.
    val uk = ukVenues
    val records = Seq(
      F(1151422, "Royal Opera House: Carmen", 2026, "Damiano Michieletto", 0, 1.3141, released = Some(java.time.LocalDate.of(2026, 11, 10))),
      F(1702759, "Royal Ballet & Opera 2026/27: Carmen", 2026, "", 0, 0.5199, released = Some(java.time.LocalDate.of(2026, 11, 10))),
      F(508142, "Royal Opera House: Carmen", 2018, "Barrie Kosky", 210, 1.0, released = Some(java.time.LocalDate.of(2018, 3, 6))),
      F(146114, "Carmen", 2011, "Someone", 156, 1.0))
    val broadcast = Seq(java.time.LocalDate.of(2026, 11, 10))
    val season = uk.take(3).map(scraped(_, "RBO Cinema Season 2026-27: Carmen", days = broadcast))
    val roh    = Seq(scraped(uk(3), "Carmen (ROH)", director = Some("Damiano Michieletto"), days = broadcast),
      scraped(uk(4), "Royal Opera House: Carmen", days = broadcast), scraped(uk(5), "Royal Opera House: Carmen", days = broadcast),
      scraped(uk(7), "Royal Opera House: Carmen", Some(2026), days = broadcast), scraped(uk(8), "Royal Opera House: Carmen (2026)", days = broadcast))
    // Flicks' page dates the production by its 2024 premiere: another season than the record's, it takes neither
    val dated = Seq(scraped(uk(6), "Royal Opera House: Carmen", Some(2024), runtime = Some(220), days = broadcast))
    val r  = shipped(season ++ roh, records)
    withClue(rendered(r, season ++ roh))(films(r, season ++ roh) shouldBe Seq(Some(TmdbId(1702759))))
    val withDated = shipped(season ++ roh ++ dated, records)
    thePoint {
      withClue(rendered(withDated, season ++ roh ++ dated))(films(withDated, season ++ roh ++ dated).flatten should not contain 1151422)
    }
  }

  "A relay crediting its production's director" should "take the house's record of the season it screens in, not the one crediting him" in {
    // UK Cineworld's and Everyman's "Royal Ballet and Opera: Tosca" {Oliver Mears} [195′] ×123, recording 38363428661,
    // screening on 5 May 2027: both seasons' records carry its title, and only the 2025/26 one credits him — the
    // screenings' season, read only of a relay stating neither director nor running time, told them apart for none. Plaza
    // Liverpool's "RBO: Tosca" [195′] took the 2025/26 record beside them.
    val uk = ukVenues
    val credited = uk.take(4).map(scraped(_, "Royal Ballet and Opera: Tosca", director = Some("Oliver Mears"), runtime = Some(195), days = toscaDays))
    val plaza    = Seq(scraped(uk(4), "RBO: Tosca", runtime = Some(195), days = toscaDays.drop(1)))
    val ls = credited ++ plaza
    val r  = shipped(ls, toscaRecords)
    withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1702784))))
  }

  "A relay screening two seasons after its house's season record of the work" should "not take that record, and take its own season's" in {
    // UK Cineworld's "Royal Ballet and Opera: Alice’s Adventures in Wonderland" {Christopher Wheeldon} [170′] ×126 and Act
    // One's "ROYAL BALLET & OPERA LIVE_ ALICE’S ADVENTURES IN WONDERLAND" [170′] (recording 38713274617) screen on 23 March
    // 2027, the day TMDB's "Royal Ballet & Opera 2026/27: Alice's Adventures in Wonderland" (1702778) airs, and took the
    // house's 2024/25 relay of the same staging: the possessive kept "Alice’s" from reading as the stage work, so neither
    // listing was read as a relay screening in a season at all. A season's record is that season's relay, encored the next
    // at most.
    val uk      = ukVenues
    val days    = Seq(java.time.LocalDate.of(2027, 3, 23))
    val earlier = F(1307003, "Royal Ballet & Opera 2024/25: Alice's Adventures in Wonderland", 2024, "Christopher Wheeldon", 170, 1.5)
    val own     = F(1702778, "Royal Ballet & Opera 2026/27: Alice's Adventures in Wonderland", 2027, "", 0, 0.75,
      released = Some(java.time.LocalDate.of(2027, 3, 23)))
    val namesake = F(789958, "Alice's Adventures in Wonderland", 2014, "Someone", 90, 3)
    val ls = uk.take(3).map(scraped(_, "Royal Ballet and Opera: Alice’s Adventures in Wonderland", director = Some("Christopher Wheeldon"),
      runtime = Some(170), days = days)) :+ scraped(uk(3), "ROYAL BALLET & OPERA LIVE_ ALICE’S ADVENTURES IN WONDERLAND", runtime = Some(170), days = days)
    val withoutOwn = shipped(ls, Seq(earlier, namesake))
    withClue(rendered(withoutOwn, ls))(films(withoutOwn, ls).flatten should not contain 1307003)
    val r = shipped(ls, Seq(earlier, own, namesake))
    thePoint {
      withClue(rendered(r, ls))(films(r, ls) shouldBe Seq(Some(TmdbId(1702778))))
    }
  }

  "A house's encore of its own recording" should "take that recording beside another house's relays of the work" in {
    // UK "Royal Ballet: La Bayadère" [2018] [170′] ×2, recording 38363428661: the Royal Ballet's 2018 recording (555004,
    // Ross MacGibbon, 128′ — the venues bill the intervals), its search's only result; kept apart from the Paris Opera
    // Ballet's "Opéra De Paris - La Bayadère" [125′] relays beside it. TMDB's records of the ballet as it holds them (en-GB).
    val uk = ukVenues
    val records = Seq(F(555004, "La Bayadère (Royal Ballet)", 2018, "Ross MacGibbon", 128, 1.3929),
      F(1300733, "La Bayadere", 2020, "Andy Sommer", 98, 1.5048, original = Some("La Bayadère")),
      F(376535, "La Bayadère", 2012, "François Roussillon", 0, 1.2959), F(1734528, "La Bayadere", 1991, "Derek Bailey", 123, 2.2894),
      F(295159, "La Bayadère", 2014, "Valery Gergiev", 127, 1.5814), F(376521, "La Bayadère", 2010, "Alexandre Tarta", 133, 1.3169),
      F(376531, "La Bayadère", 2011, "Ross MacGibbon", 166, 1.3696), F(142479, "La Scala Ballet: La Bayadère", 2006, "Tina Protasoni", 126, 1.3027),
      F(303268, "Bolshoi Ballet: La Bayadère", 2013, "Vincent Bataillon", 125, 0.8529), F(559531, "Bolshoi Ballet: La Bayadère", 2019, "", 200, 1.0722))
    val royal = uk.take(2).map(scraped(_, "Royal Ballet: La Bayadère", Some(2018), runtime = Some(170)))
    val paris = uk.slice(2, 7).map(scraped(_, "Opéra De Paris - La Bayadère", runtime = Some(125))) ++
      Seq(scraped(uk(7), "Opera De Paris - La Bayadere", runtime = Some(125)), scraped(uk(8), "La Bayadere - Opera de Paris", runtime = Some(125)),
        scraped(uk(9), "Opéra de Paris: La Bayadère", runtime = Some(125)), scraped(uk(10), "Opéra de Paris: La Bayadère"),
        scraped(uk(11), "Opéra de Paris Ballet Season - La Bayadère"), scraped(uk(12), "Opéra de Paris Ballet - La Bayadère (12A tbc)"),
        scraped(uk(13), "On Screen: La Bayadere (12A)", runtime = Some(125)), scraped(uk(14), "Ballet - La Bayadère"))
    val ls = royal ++ paris
    val r  = shipped(ls, records)
    withClue(rendered(r, ls))(films(r, royal) shouldBe Seq(Some(TmdbId(555004))))
  }

  "A ballet company's relay crediting its screen director" should "not take another house's recording of its work by that director" in {
    // UK Odeon's "English National Ballet: The Sleeping Beauty" {Ross MacGibbon} [144′] ×22 took the Royal Ballet's 2017
    // recording (TMDB 446902, also his) by his credit; ENB's 2026 relay is 1760605, his too.
    val films2 = Seq(F(446902, "The Sleeping Beauty", 2017, "Ross MacGibbon", 138, 0.7989, alternatives = Seq("The Sleeping Beauty (The Royal Ballet)")),
      F(1760605, "English National Ballet presents The Sleeping Beauty", 2026, "Ross MacGibbon", 160, 1.0496),
      F(142506, "Romeo & Juliet - The Royal Ballet", 2007, "Ross MacGibbon", 140, 1.0098),
      F(1747420, "The Sleeping Beauty", 1989, "Someone", 90, 2))
    val ls = Seq(KinoMuza, Helios, Multikino).map(listing(_, "English National Ballet: The Sleeping Beauty", None, Some("Ross MacGibbon"), Some(144)))
    val r = shipped(ls, films2)
    withClue(rendered(r, ls))(films(r, ls).flatten should not contain 446902)
  }

  "A library-filed re-release title" should "be searched with its article in front, and take its film" in {
    // DE Filmpalast venues bill "Tribute von Panem - Mockingjay Teil 2 (WA: 2026), Die" ×5. Searched as filed, only its
    // pieces found films ("Tribute von Panem" ranks Catching Fire first) and its no-match leaned to Catching Fire.
    // TMDB's de-DE answers, as its search gave them (2026-10-12); any other question finds nothing.
    val films = Seq(F(101299, "Die Tribute von Panem – Catching Fire", 2013, "Francis Lawrence", 146, 40),
      F(131631, "Die Tribute von Panem – Mockingjay Teil 1", 2014, "Francis Lawrence", 123, 45),
      F(70160, "Die Tribute von Panem – The Hunger Games", 2012, "Gary Ross", 142, 35),
      F(131634, "Die Tribute von Panem – Mockingjay Teil 2", 2015, "Francis Lawrence", 137, 30),
      F(1300968, "Die Tribute von Panem: Sunrise on the Reaping", 2026, "Francis Lawrence", 0, 30),
      F(1755383, "Die Zauberflöte - Mozartwoche 2026", 2026, "", 0, 1))
    val searched = Map(
      "Tribute von Panem"     -> Seq(101299, 131631, 70160, 131634, 1300968),
      "Die Tribute von Panem" -> Seq(101299, 131631, 70160, 131634, 1300968),
      "2026), Die"            -> Seq(1755383),
      "Die Tribute von Panem - Mockingjay Teil 2 (WA: 2026)" -> Seq(131631, 131634),
      "Die Tribute von Panem - Mockingjay Teil 2 (WA"        -> Seq(131631, 131634),
      "Mockingjay Teil 2"     -> Seq(131634))
    val table = new FilmTable(films, normalizer)
    val lookups = FilmTable.searching(table) {
      case CandidateQuery.Title(text) => Answer.Known(searched.getOrElse(text.trim, Nil).flatMap(id => films.find(_.id == id))
        .map(f => Hit(TmdbId(f.id), f.title, None, Some(f.year), f.popularity)))
      case _ => Answer.Known(Nil)
    }
    val filed = Seq(KinoMuza, Helios).map(venue => Listing.of(venue, models.CinemaMovie(models.Movie("Tribute von Panem - Mockingjay Teil 2 (WA: 2026), Die"),
      venue, None, None, None, Nil, Nil, Seq(models.Showtime(java.time.LocalDateTime.of(2099, 3, 1, 18, 0), None))), normalizer))
    val r = IdentityResolver.resolve(filed, lookups, normalizer, ResolveInputs.Unpinned)
    withClue(rendered(r, filed))(filed.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(TmdbId(131634))))
    filed.head.title shouldBe "Die Tribute von Panem - Mockingjay Teil 2 (WA: 2026)"
    filed.head.rawTitle shouldBe "Tribute von Panem - Mockingjay Teil 2 (WA: 2026), Die"
    // its search form is the tidied title's, never the filed one's
    filed.head.searchTitle shouldBe Some(normalizer.apiQuery(filed.head.title).trim).filter(_ != filed.head.title)
    filed.head.searchTitle.exists(_.endsWith(", Die")) shouldBe false
  }

  "A listing publishing its original title and director" should "take no film that original title names when it is only a part of the billing" in {
    // DE Casablanca Zwickau's "Ping Pong Session" (kinoheld: original "Ping Pong", {Yu Tianji}), a one-off Friday-night
    // event at the Alter Gasometer: the original title and credit are those of the 2025 short a search for the billing
    // hit, copied onto the ticket page, so they cannot confirm that short (420ca72a4 took it; run 38578038277)
    val films = Seq(F(68543, "Ping Pong", 1987, "Po-Chih Leong", 100, 8), F(607487, "Ping Pong", 1968, "Someone Else", 90, 6),
      F(1559695, "Ping Pong", 2025, "Yu Tianji", 16, 0.3), F(859777, "Ping Pong", 1971, "Another One", 80, 0.3))
    val l = listing(Multikino, "Ping Pong Session", director = Some("Yu Tianji")).copy(originalTitle = Some("Ping Pong"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe None)
  }

  "A title dating its film inside a studio's bracket" should "take the film of that title from that year" in {
    // UK Windmill Littlehampton's "DRACULA (Hammer 1958) 4K Restoration - Directors Cut" [86′] (capture 2026-10-13): Fisher's
    // 1958 Dracula, fourth in TMDB's search for "Dracula" behind the 2025 film; the year sits beside the studio's name
    val films = Seq(F(1246049, "Dracula", 2025, "Luc Besson", 130, 60), F(138, "Dracula", 1931, "Tod Browning", 75, 30),
      F(11868, "Dracula", 1958, "Terence Fisher", 82, 15), F(355536, "Director's Cut", 2016, "Adam Rifkin", 90, 2))
    val l = listing(KinoMuza, "DRACULA (Hammer 1958) 4K Restoration - Directors Cut", runtime = Some(86)).copy(searchTitle = Some("DRACULA (Hammer 1958)"))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(11868)))
    // a re-release's year in the bracket dates no film
    val rerelease = listing(KinoMuza, "DRACULA (Re-release 2025)", runtime = Some(86))
    thePoint {
      withClue(shipped(Seq(rerelease), films).decisionOf(rerelease.key).render)(shipped(Seq(rerelease), films).decisionOf(rerelease.key).film should not be Some(1246049))
    }
  }

  "A short" should "not be taken for a screening billing no running time and no shorts, its title naming a feature too" in {
    // DE Central im Bürgerbräu's "GINA - mit der Domschule Würzburg" (recording 38666576506) pooled to TMDB's 7-minute
    // "Gina", beside three feature-length "Gina"s: a slot billing a title and nothing else screens the feature. Its slice
    // (IdentitySliceCasesSpec) holds the pooled take; here the bare title's own reading.
    val films = Seq(F(1193753, "Gina", 2022, "Ayu Lestari", 7, 3), F(1292252, "Gina", 2024, "Someone Else", 98, 0.4),
      F(1555773, "Gina", 2025, "Another One", 97, 0.3), F(673591, "Gina", 2026, "A Third", 95, 0.3))
    val ls    = Seq(Multikino, Helios).map(listing(_, "Gina"))
    val r     = shipped(ls, films)
    // a no-match's card keeps the ratings of the film it leans to: no more the short's than its take
    withClue(rendered(r, ls))(
      ls.flatMap(l => r.decisionOf(l.key).film ++ r.decisionOf(l.key).leaning.map(_.film)) should not contain 1193753)
  }

  it should "not be taken by one piece of a billing that says more than its title, the venue billing no short" in {
    // DE Caligari FilmBühne Wiesbaden's "UNLESS WE DANCE - QUEERE FILME ZUR LÄNGSTEN NACHT" (recording 38713274617) took
    // TMDB's 14-minute "A Menos que bailemos" ("Unless We Dance") by its first piece: an evening of queer films named
    // after the short, no feature beside it. A short screened alone is billed by its own title; one a billing names only
    // by a piece is the programme's namesake. Its slice (IdentitySliceCasesSpec) holds the take.
    val films = Seq(F(1103660, "Unless We Dance", 2023, "Someone", 14, 1))
    val programme = listing(Multikino, "UNLESS WE DANCE - QUEERE FILME ZUR LÄNGSTEN NACHT")
    val d = shipped(Seq(programme), films).decisionOf(programme.key)
    withClue(d.render)(d.film shouldBe None)
    // the venue billing a short by its running time still takes it
    val timed = listing(Multikino, "UNLESS WE DANCE - QUEERE FILME ZUR LÄNGSTEN NACHT", runtime = Some(14))
    thePoint {
      shipped(Seq(timed), films).decisionOf(timed.key).film shouldBe Some(TmdbId(1103660))
    }
  }

  it should "still be taken under a series' banner before it, with a talk after it, or signed with its venue's name" in {
    // DE "WIEDERBEGEGNUNGEN MIT EINEM FILM: NUIT ET BROUILLARD" ×2 is Resnais's 32-minute film; UK Phoenix Leicester's
    // "After Eight - The Story of Satpal Ram + Q&A" the 2025 short (TMDB also titles it "After Eight") with its talk; PL
    // Nasze Kino's "Warsztat Świętego Mikołaja / dubbing - Nasze Kino" Disney's 1932 short.
    val night = F(803, "Nuit et brouillard", 1956, "Alain Resnais", 32, 3)
    val afterEight = F(1576335, "After Eight: The Story of Satpal Ram", 2025, "Someone", 30, 1, alternatives = Seq("After Eight"))
    val workshop = F(67167, "Warsztat Świętego Mikołaja", 1932, "Wilfred Jackson", 7, 1)
    val untaken = (venue: String, title: String, f: F) => ShortFilms.billedBeyond(MeasuredListing(title),
      Film(f.title, f.original, f.alternatives, Some(f.year), Some(f.runtime)), venue)
    untaken("Lichtwerk", "WIEDERBEGEGNUNGEN MIT EINEM FILM: NUIT ET BROUILLARD", night) shouldBe false
    untaken("Phoenix Cinema and Art Centre Leicester", "After Eight - The Story of Satpal Ram + Q&A", afterEight) shouldBe false
    untaken("Nasze Kino", "Warsztat Świętego Mikołaja / dubbing - Nasze Kino", workshop) shouldBe false
    val unless = F(1103660, "Unless We Dance", 2023, "Someone", 14, 1)
    untaken("Caligari FilmBühne Wiesbaden", "UNLESS WE DANCE - QUEERE FILME ZUR LÄNGSTEN NACHT", unless) shouldBe true
    // what dates or prints a screening is no word of the billing's own: a format, a month, an edition
    untaken("Caligari FilmBühne Wiesbaden", "UNLESS WE DANCE (OmU)", unless) shouldBe false
    untaken("Caligari FilmBühne Wiesbaden", "UNLESS WE DANCE - Oktober", unless) shouldBe false
    untaken("Caligari FilmBühne Wiesbaden", "UNLESS WE DANCE 2026", unless) shouldBe false
    val banner = listing(Multikino, "WIEDERBEGEGNUNGEN MIT EINEM FILM: NUIT ET BROUILLARD")
    thePoint {
      withClue(shipped(Seq(banner), Seq(night)).decisionOf(banner.key).render)(
        shipped(Seq(banner), Seq(night)).decisionOf(banner.key).film shouldBe Some(TmdbId(803)))
    }
  }

  it should "still be taken alone where no feature shares its title" in {
    val films = Seq(F(1193753, "Gina", 2022, "Ayu Lestari", 7, 1))
    val l = listing(Multikino, "Gina")
    shipped(Seq(l), films).decisionOf(l.key).film shouldBe Some(TmdbId(1193753))
  }

  it should "not be taken for a listing stating a feature's running time, which its evidence weighs" in {
    val films = Seq(F(1193753, "Gina", 2022, "Ayu Lestari", 7, 1))
    val l = listing(Multikino, "Gina", runtime = Some(95))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe None)
  }

  it should "still be taken where the venue bills a short: by its running time, or by its billing's words" in {
    val films = Seq(F(1193753, "Gina", 2022, "Ayu Lestari", 7, 1))
    val timed = listing(Multikino, "Gina", runtime = Some(7))
    shipped(Seq(timed), films).decisionOf(timed.key).film shouldBe Some(TmdbId(1193753))
    val billed = listing(Multikino, "Gina (Kurzfilm)")
    thePoint {
      shipped(Seq(billed), films).decisionOf(billed.key).film shouldBe Some(TmdbId(1193753))
    }
  }

  it should "still be taken where the venue's TMDB-keyed feed links that very short" in {
    val films = Seq(F(1193753, "Gina", 2022, "Ayu Lestari", 7, 1))
    val l = listing(Multikino, "Gina").copy(catalogueIds = Seq(CatalogueId("cineamo", "1193753m")))
    val d = shipped(Seq(l), films).decisionOf(l.key)
    withClue(d.render)(d.film shouldBe Some(TmdbId(1193753)))
  }

  "The calibration" should "load from an artefact in its own format, the fixture as the real one" in {
    weights.version shouldBe "test-fixture-2"
    IdentityCalibration.resolver.scopes.keySet shouldBe weights.scopes.keySet
  }
}
