package services.identity

import models.TmdbId
import services.identity.measures.{Film, IdentityMeasures, Measure, MeasuredListing, PinnedGateMeasures}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.measures.IdentityMeasures.{ListingFilm, ListingListing}
import Measure.{Category, Missing, Number}
import services.identity.vocabulary.Hit
import tools.ThePoint.thePoint

/**
 * `identity-weights.json` is DATA fitted by `scripts.IdentityCalibrate`
 * (docs/design/identity-resolver.md §14). These checks pin that it loads, that it is
 * internally sound, and that it puts the HISTORICAL cases on the right side. The cases are test
 * labels only — the calibration never reads them — each written from its incident as the venues and
 * TMDB published it.
 */
class IdentityCalibrationSpec extends AnyFlatSpec with Matchers {

  private val model = IdentityCalibration.resolver

  private def film(l: MeasuredListing, f: Film): Double =
    model.probability(ListingFilm, IdentityMeasures.listingFilm(l, f, searchRank = None, rivals = 0, corroboratingVenues = 0))

  /** `body`, the listing-to-film probability `p` and its explanation named in a failure. */
  private def explained[A](p: Double, l: MeasuredListing, f: Film)(body: => A): A =
    withClue(s"p=$p ${model.explain(ListingFilm, IdentityMeasures.listingFilm(l, f, None, 0, 0))}")(body)

  private def listings(a: MeasuredListing, b: MeasuredListing, sameVenue: Boolean): Double =
    model.probability(ListingListing, IdentityMeasures.listingListing(a, b, if (sameVenue) IdentityMeasures.Venues.Same else IdentityMeasures.Venues.Different, sharedChainId = IdentityMeasures.SharedChainId.Unshared))

  "identity-weights.json" should "load, with both scopes, their calibration and their thresholds" in {
    thePoint {
      model.scopes.keySet shouldBe Set(ListingFilm, ListingListing)
      model.scopes.values.foreach { s =>
        s.signals should not be empty
        s.calibration.logOdds should not be empty
        s.calibration.probabilities shouldBe sorted
      }
      model.scopes(ListingFilm).thresholds.keySet should contain allOf ("showRatings", "cannotLink")
      model.provenance.keySet should contain allOf ("script", "labels", "splits", "epsilon")
    }
  }

  it should "only carry cannot-link rules whose measured false-veto bound is under the stated epsilon" in {
    val epsilon = model.provenance("epsilon").toDouble
    thePoint {
      model.cannotLinks should not be empty
      model.cannotLinks.foreach { r =>
        r.scope should (be(ListingFilm) or be(ListingListing))
        r.all should not be empty
        r.support should be > 0
        withClue(r.name)(r.falseVetoBound should be <= epsilon)
      }
    }
  }

  it should "weigh a category naming more of the other side no lower than one naming less, in every scope" in {
    // IdentityMeasures.EvidenceOrder, fitted by pool-adjacent-violators in IdentityCalibrate: an
    // unconstrained table once put "Ken Russell's The Devils" (decorated) below Tommy (no shared word).
    thePoint {
      for ((scope, m) <- model.scopes; (signal, order) <- IdentityMeasures.EvidenceOrder; w <- m.signals.get(signal)) {
        val weights = order.flatMap(c => w.categories.get(c).map(c -> _))
        weights.sliding(2).foreach {
          case Seq((stronger, a), (weaker, b)) => withClue(s"$scope $signal: $stronger $a vs $weaker $b")(a should be >= b)
          case _                               => ()
        }
      }
    }
  }

  it should "weigh missing evidence as its own value, never as agreement" in {
    val bare = MeasuredListing("Anything")
    val m = IdentityMeasures.listingFilm(bare, Film("Anything", year = Some(2020)), None, 0, 0)
    m("year.delta") shouldBe Missing("listing")
    m("director") shouldBe Missing("listing")
    val director = model.contributions(ListingFilm, m).toMap.apply("director")
    thePoint {
      director shouldBe model.scopes(ListingFilm).signals("director").missing.getOrElse("listing", 0.0)
    }
  }

  "an evidence class" should "lend its measured probability only when every condition holds, never on missing evidence" in {
    import IdentityCalibration.{Condition, EvidenceClass}
    val topHit = EvidenceClass("title=exact AND search.rank<=1 AND rivals<=0.5", ListingFilm,
      Seq(Condition("title", in = Seq("exact")), Condition("search.rank", atMost = Some(1)), Condition("rivals", atMost = Some(0.5))),
      probability = 0.99)
    val m = model.copy(evidenceClasses = Seq(topHit))
    def measured(rank: Option[Int], rivals: Int) = IdentityMeasures.listingFilm(MeasuredListing("Aaram"), Film("Aaram"), rank, rivals, 0)
    thePoint {
      m.classProbability(ListingFilm, measured(Some(1), 0)) shouldBe Some(0.99)
      m.classProbability(ListingFilm, measured(Some(2), 0)) shouldBe None
      m.classProbability(ListingFilm, measured(Some(1), 1)) shouldBe None
      m.classProbability(ListingFilm, measured(None, 0)) shouldBe None
      m.classProbability(ListingListing, measured(Some(1), 0)) shouldBe None
      model.copy(evidenceClasses = Nil).classProbability(ListingFilm, measured(Some(1), 0)) shouldBe None
    }
  }

  "identity-weights.json's evidence classes" should "each be measured within the wrong rate ratings are shown at" in {
    val target = model.scopes(ListingFilm).thresholds("showRatings").measured("targetWrongRate")
    thePoint {
      model.evidenceClasses should not be empty
      model.evidenceClasses.foreach { c =>
        withClue(c.name) {
          c.all should not be empty
          c.measured("fittingWrongUpper") should be <= target
          c.probability shouldBe (1 - c.measured("fittingWrongUpper")) +- 1e-12
          model.showsRatings(c.probability) shouldBe true
        }
      }
    }
  }

  // ── the historical cases (docs/design/identity-resolver.md §1.1) ──────────────────────

  private val samsonMet   = MeasuredListing("Samson i Dalila", year = Some(2026), directors = Seq("Darko Tresnjak"))
  private val deMille     = Film("Samson i Dalila", Some("Samson and Delilah"), year = Some(1949), runtime = Some(131),
                                 directors = Some(Seq("Cecil B. DeMille")), countries = Some(Seq("US")))
  private val faustMeda   = MeasuredListing("Zärtlich kreist die Faust", year = Some(1990), runtime = Some(70),
                                    directors = Seq("Hilde Bechert", "Klaus Dexel"))
  private val murnau      = Film("Faust – Eine deutsche Volkssage", Some("Faust"), year = Some(1926), runtime = Some(107),
                                 directors = Some(Seq("F. W. Murnau")), countries = Some(Seq("DE")))
  private val itEndsWithUs = MeasuredListing("It Ends with Us", runtime = Some(130), directors = Seq("Justin Baldoni"))
  private val itEnds       = Film("It Ends", year = Some(2025), runtime = Some(89), directors = Some(Seq("Alexander Ullom")))
  private val itEndsWithUsFilm = Film("It Ends with Us", year = Some(2024), runtime = Some(131), directors = Some(Seq("Justin Baldoni")))
  private val starIsBorn2018 = MeasuredListing("A Star is Born (2018)", runtime = Some(136), directors = Seq("Bradley Cooper"))
  private val cukor        = Film("A Star Is Born", year = Some(1954), runtime = Some(176), directors = Some(Seq("George Cukor")))
  private val cooper       = Film("A Star Is Born", year = Some(2018), runtime = Some(136), directors = Some(Seq("Bradley Cooper")))
  private val rboTosca     = MeasuredListing("RBO Cinema Season 2026-27: Tosca", runtime = Some(195), directors = Seq("Oliver Mears"))
  private val tosca1941    = Film("Tosca", Some("Tosca"), year = Some(1941), runtime = Some(105), directors = Some(Seq("Carl Koch")))
  private val happyKinoteka = MeasuredListing("Happy Together", year = Some(1997), directors = Seq("Wong Kar Wai"))
  private val happy2018    = Film("Happy Together", Some("해피 투게더"), year = Some(2018), runtime = Some(112), directors = Some(Seq("Kim Jeong-hwan")))
  private val rozmowa      = MeasuredListing("Rozmowa", originalTitle = Some("The Conversation"), year = Some(2026), runtime = Some(113),
                                     directors = Seq("Francis Ford Coppola"))
  private val conversation = Film("Rozmowa", Some("The Conversation"), year = Some(1974), runtime = Some(113),
                                  directors = Some(Seq("Francis Ford Coppola")))
  private val yourNameNh   = MeasuredListing("Twoje imię", originalTitle = Some("Your Name (re-release)"), runtime = Some(83),
                                     directors = Seq("Makoto Shinkai"))
  private val yourName     = Film("Twoje imię", Some("君の名は。"), alternativeTitles = Seq("Your Name."), year = Some(2016),
                                  runtime = Some(106), directors = Some(Seq("Makoto Shinkai")))

  private val differentFilms: Seq[(String, MeasuredListing, Film)] = Seq(
    ("the Met's 2026 Samson i Dalila is not DeMille's 1949 film", samsonMet, deMille),
    ("Zärtlich kreist die Faust is not Murnau's Faust", faustMeda, murnau),
    ("It Ends with Us is not It Ends", itEndsWithUs, itEnds),
    ("Bradley Cooper's A Star Is Born is not Cukor's", starIsBorn2018, cukor),
    ("the RBO's 2026 Tosca relay is not the 1941 Tosca", rboTosca, tosca1941),
    ("Wong Kar Wai's Happy Together is not Kim Jeong-hwan's", happyKinoteka, happy2018))

  private val sameFilms: Seq[(String, MeasuredListing, Film)] = Seq(
    ("It Ends with Us is It Ends with Us", itEndsWithUs, itEndsWithUsFilm),
    ("Bradley Cooper's A Star Is Born is the 2018 film", starIsBorn2018, cooper))

  // Once a KNOWN REGRESSION of the r5 refit (docs/design/identity-resolver.md §15.8): a 23-minute runtime gap weighs −3.26,
  // and "Your Name (re-release)" against "Your Name." weighed −2.52 as a `segment`. Read without its version tag
  // (`VersionTags`) the original title is the film's own (`match`), and the same director (+4.22) carries it.
  it should "join: an 83-minute Your Name re-release is still Shinkai's film" in {
    thePoint {
      film(yourNameNh, yourName) should be > 0.5
      model.cannotLink(ListingFilm, IdentityMeasures.listingFilm(yourNameNh, yourName, None, 0, 0)) shouldBe None
    }
  }

  differentFilms.foreach { case (name, l, f) =>
    it should s"keep apart: $name" in {
      val p = film(l, f)
      thePoint {
        explained(p, l, f) {
          model.showsRatings(p) shouldBe false
          p should be < 0.5
        }
      }
    }
  }

  sameFilms.foreach { case (name, l, f) =>
    it should s"join: $name" in {
      val p = film(l, f)
      thePoint {
        explained(p, l, f) {
          p should be > 0.5
          model.cannotLink(ListingFilm, IdentityMeasures.listingFilm(l, f, None, 0, 0)) shouldBe None
        }
      }
    }
  }

  // Kinoteka lists Coppola's 1974 "Rozmowa" at its 2026 screening year. Beside the same director the
  // year dates the screening (`IdentityMeasures.listingFilm` reads it as absent), so neither the
  // certified learned year veto nor the score reads it — both did until 2026-09-27.
  it should "not keep Kinoteka's screening-year Rozmowa from Coppola's film on the year" in {
    thePoint {
      model.cannotLink(ListingFilm, IdentityMeasures.listingFilm(rozmowa, conversation, None, 0, 0)) shouldBe None
    }
  }

  it should "score Kinoteka's screening-year Rozmowa as Coppola's film" in {
    thePoint {
      film(rozmowa, conversation) should be > 0.5
    }
  }

  private val differentListings: Seq[(String, MeasuredListing, MeasuredListing, Boolean)] = Seq(
    ("Arc Blackpool's Belle (2013) and Belle (2021)",
      MeasuredListing("Belle (2013)", runtime = Some(104), directors = Seq("Amma Asante")),
      MeasuredListing("Belle (2021)", runtime = Some(122), directors = Seq("Mamoru Hosoda")), true),
    ("Marion Theatre's Planet of the Apes and Planet of the Apes (2001)",
      MeasuredListing("Planet of the Apes", runtime = Some(112), directors = Seq("Franklin J. Schaffner")),
      MeasuredListing("Planet of the Apes (2001)", runtime = Some(119), directors = Seq("Tim Burton")), true),
    ("Ang Lee's and Georgia Oakley's Sinn und Sinnlichkeit",
      MeasuredListing("Sinn und Sinnlichkeit", Some("Sense and Sensibility"), year = Some(1995), runtime = Some(135), directors = Seq("Ang Lee")),
      MeasuredListing("Sinn und Sinnlichkeit", Some("Sense and Sensibility"), year = Some(2026), runtime = Some(132), directors = Seq("Georgia Oakley")), false),
    ("Lalka (2026) and Lalka (ale to horror)",
      MeasuredListing("Lalka", year = Some(2026), runtime = Some(162)),
      MeasuredListing("Lalka (ale to horror)", year = Some(2025), runtime = Some(82)), true))

  differentListings.foreach { case (name, a, b, sameVenue) =>
    it should s"keep apart the listings: $name" in {
      thePoint {
        listings(a, b, sameVenue) should be < 0.5
      }
    }
  }

  it should "join a banner-decorated spelling that states its plain sibling's year" in {
    thePoint {
      listings(MeasuredListing("Lalka", year = Some(2026), runtime = Some(162)), MeasuredListing("Lalka | PREMIERA", year = Some(2026)),
        sameVenue = false) should be > 0.5
    }
  }

  private def listingsApart(a: MeasuredListing, b: MeasuredListing, sameVenue: Boolean) =
    LearnedCannotLinks.learnedListingListing(model, IdentityMeasures.listingListing(a, b, if (sameVenue) IdentityMeasures.Venues.Same else IdentityMeasures.Venues.Different, sharedChainId = IdentityMeasures.SharedChainId.Unshared))

  private def filmDenied(l: MeasuredListing, f: Film, corroborating: Int) = {
    val measures = IdentityMeasures.listingFilm(l, f, searchRank = None, rivals = 0, corroboratingVenues = corroborating)
    LearnedCannotLinks.learnedListingFilm(model, measures, new EvidenceWeights(model).factsProbability(measures))
  }

  "a learned listing-film cannot-link" should "not deny a film on its probability when the facts the listing compares agree with it" in {
    // PL, Kino Łuków's "Vincent. Legenda oceanu" at 88 minutes: TMDB's "The Last Whale Singer" (91)
    // carries no Polish title, so the title reads as an overlap (−3.95) and, beside the runtime's
    // +0.82, the listing's own facts score below the cut — the title's doing, not the runtime's. The denial kept apart the 117 listings pooled on the film
    // and the 60 bare spellings of the same title joined to both.
    val whale = Film("The Last Whale Singer", Some("The Last Whale Singer"), Seq("Vincent et la prophétie des mers"),
      year = Some(2026), runtime = Some(91), directors = Some(Seq("Reza Memari")))
    thePoint {
      filmDenied(MeasuredListing("Vincent. Legenda oceanu", runtime = Some(88)), whale, corroborating = 36) shouldBe None
    }
  }

  it should "not deny a film on its probability when only the screening's length is off" in {
    // The runtime a venue bills is its screening's, not the film's: CK Lublin's Halloween "Martwe zło 2" at 121 minutes
    // (the film runs 84), Kino Piast's pre-premiere "Ojczyzna" at a round 120 (82), Kino Spektrum's "Akademia Polskiego
    // Filmu" lecture around the 1937 "Znachor" at 150 (98). A runtime vetoes through the learned rules certified on it.
    val evilDead = Film("Martwe zło 2", year = Some(1987), runtime = Some(84), directors = Some(Seq("Sam Raimi")))
    filmDenied(MeasuredListing("Martwe zło 2", runtime = Some(121)), evilDead, corroborating = 4) shouldBe None
    val znachor = Film("Znachor", year = Some(1937), runtime = Some(98), directors = Some(Seq("Michał Waszyński")))
    thePoint {
      filmDenied(MeasuredListing("Akademia Polskiego Filmu: Znachor (1937) | Gatunki międzywojnia II: melodramat", runtime = Some(150)),
        znachor, corroborating = 0) shouldBe None
      // a gap the certified runtime rules cover still denies it
      filmDenied(MeasuredListing("Martwe zło 2", runtime = Some(200)), evilDead, corroborating = 4) shouldBe defined
    }
  }

  // PL Cinema City's "André Rieu. Pada śnieg!" (2026, 170 min, billed Holandia, "André Rieu Studios"): TMDB's 1707785
  // "Andre Rieu's 2026 Christmas Concert Let It Snow" (2026, 165) credits no director and dates it in the US, its
  // distributor's country, not the production's. The full mismatch (-4.31) outweighed the year (+3.40) and the
  // probability cut denied the film to all 30 venues, keeping them apart from the three that took it.
  private val letItSnow = Film("Andre Rieu's 2026 Christmas Concert Let It Snow", Some("Andre Rieu's 2026 Christmas Concert Let It Snow"),
    year = Some(2026), runtime = Some(165), directors = Some(Nil), countries = Some(Seq("US")), popularity = Some(0.375))
  private val cinemaCityRieu = MeasuredListing("André Rieu. Pada śnieg!", year = Some(2026), runtime = Some(170),
    directors = Seq("André Rieu Studios"), countries = Seq("Holandia"))
  private def countryAgainst(f: Film) = IdentityMeasures.listingFilm(cinemaCityRieu, f, None, 0, 3)("country")

  it should "weigh a country mismatch for less against a concert's record that credits no director" in {
    thePoint {
      filmDenied(cinemaCityRieu, letItSnow, corroborating = 3) shouldBe None
      countryAgainst(letItSnow) shouldBe Category("concert-mismatch")
    }
  }

  it should "still weigh a country mismatch whole against a record that credits a director, or is no concert's" in {
    thePoint {
      countryAgainst(letItSnow.copy(directors = Some(Seq("Michael Hayes")))) shouldBe Category("mismatch")
      // a stage relay's record crediting no director: its country is the house's, which tells look-alike productions apart
      countryAgainst(Film("Royal Ballet & Opera 2026/27: Alice's Adventures in Wonderland", year = Some(2026), directors = Some(Nil),
        countries = Some(Seq("GB")))) shouldBe Category("mismatch")
      // credits not fetched is not crediting nobody
      countryAgainst(letItSnow.copy(directors = None)) shouldBe Category("mismatch")
    }
  }

  it should "still deny it when a compared fact weighs against the film" in {
    val whale = Film("The Last Whale Singer", runtime = Some(91), year = Some(2026), directors = Some(Seq("Reza Memari")))
    thePoint {
      filmDenied(MeasuredListing("Vincent. Legenda oceanu", runtime = Some(9), directors = Seq("Pavel Hrubas")), whale, corroborating = 0) shouldBe defined
    }
  }

  "a learned listing-listing cannot-link" should "never keep apart two listings that compare no fact both published" in {
    // PL: a bare or bannered spelling beside its credited decorated siblings — the title relation
    // (and where they are) is all the pair measures, and that is a score, never a veto.
    thePoint {
      listingsApart(MeasuredListing("Tony"), MeasuredListing("Kino bez barier: Tony (AD + CC)", year = Some(2026), directors = Seq("Matt Johnson")),
        sameVenue = false) shouldBe None
      listingsApart(MeasuredListing("Lalka (2026)"), MeasuredListing("Filmowy Klub Seniora: LALKA", year = Some(2026), directors = Seq("Maciej Kawalski")),
        sameVenue = false) shouldBe None
      listingsApart(MeasuredListing("Wajda: Re-wizje. Bez znieczulenia"), MeasuredListing("BEZ ZNIECZULENIA (1978) | „PRZEGLĄD WAJDA: re-wizje”"),
        sameVenue = false) shouldBe None
    }
  }

  it should "never keep apart one venue's two spellings, one carrying the other's whole title, whose facts agree" in {
    // PL, one venue's "Lalka (2026)" and "Lalka (2026) | seans DKF Projekcja": the same year in
    // each, and a venue listing two spellings is all that weighs against one film.
    thePoint {
      listingsApart(MeasuredListing("Lalka (2026)"), MeasuredListing("Lalka (2026) | seans DKF Projekcja", year = Some(2026)), sameVenue = true) shouldBe None
      listingsApart(MeasuredListing("Pucio kocha zwierzaki", year = Some(2026), runtime = Some(60)),
        MeasuredListing("PUCIO KOCHA ZWIERZAKI 2D DUB. SPS", year = Some(2026), runtime = Some(60)), sameVenue = true) shouldBe None
    }
  }

  it should "still keep apart two listings a fact both published contradicts" in {
    listingsApart(MeasuredListing("Lalka", year = Some(2026), runtime = Some(162)), MeasuredListing("Lalka (ale to horror)", year = Some(2025), runtime = Some(82)),
      sameVenue = true) shouldBe defined
    // UK, one venue's two live-viewing events: the same crew and running time, and titles naming two
    // cities — the venue lists them apart.
    listingsApart(MeasuredListing("BTS 'ARIRANG' IN BUENOS AIRES: LIVE VIEWING", runtime = Some(195), directors = Seq("Jungjae HA")),
      MeasuredListing("BTS 'ARIRANG' IN SÃO PAULO: LIVE VIEWING", runtime = Some(195), directors = Seq("Jungjae HA")), sameVenue = true) shouldBe defined
    // DE: Sheri Hagen's "Billie" (2025) and James Erskine's "Billie – Legende des Jazz" (2020) — the
    // shorter title a whole segment of the longer, measured in either order, a year and a director apart.
    val hagen   = MeasuredListing("Billie", year = Some(2025), directors = Seq("Sheri Hagen"))
    val erskine = MeasuredListing("Billie – Legende des Jazz", year = Some(2020), directors = Seq("James Erskine"))
    thePoint {
      listingsApart(hagen, erskine, sameVenue = false) shouldBe defined
      listingsApart(erskine, hagen, sameVenue = false) shouldBe defined
      // The director alone, when one states its year in a bracket and the other in a field.
      listingsApart(hagen, MeasuredListing("Billie – Legende des Jazz (2020)", directors = Seq("James Erskine")), sameVenue = false) shouldBe defined
    }
  }

  "a listing's title search" should "rank the film at its best over the listing's own queries and count the films its title names as closely" in {
    val l = MeasuredListing("Kill Bill", rawTitle = Some("Kill Bill: The Whole Bloody Affair"))
    val answers = Map(
      "Kill Bill" -> Seq(Hit(TmdbId(24), "Kill Bill: Vol. 1", None, Some(2003), 50), Hit(TmdbId(414419), "Kill Bill: The Whole Bloody Affair", None, Some(2011), 5)),
      "Kill Bill: The Whole Bloody Affair" -> Seq(Hit(TmdbId(414419), "Kill Bill: The Whole Bloody Affair", None, Some(2011), 5)))
    val s = PinnedGateMeasures.titleSearch(l, TmdbId(414419), answers.get).get
    s shouldBe models.TitleSearch(IdentityMeasures.key("Kill Bill"), Some(1), 0)
    PinnedGateMeasures.titleSearch(l, TmdbId(7), answers.get).get.rank shouldBe None
    PinnedGateMeasures.titleSearch(l, TmdbId(414419), _ => None) shouldBe None
    val namesakes = Map("Lalka" -> Seq(Hit(TmdbId(1), "Lalka", None, Some(1968), 3), Hit(TmdbId(2), "Lalka", None, Some(2026), 9)))
    thePoint {
      PinnedGateMeasures.titleSearch(MeasuredListing("Lalka"), TmdbId(2), namesakes.get).get shouldBe models.TitleSearch("lalka", Some(2), 1)
    }
  }

  it should "stay the pinned gate's measurement while the resolver's queries move on" in {
    // The resolver de-decorates a banner split's remainder; the stored title searches the live gate
    // reads were measured without it, and a shadow-only resolver change may not move a stored row.
    val l = MeasuredListing("Throwback: Donnie Darko (25th Anniversary)")
    IdentityMeasures.searchQueries(l) should contain ("Donnie Darko")
    PinnedGateMeasures.searchQueries(l) should not contain "Donnie Darko"
    val answers = Map("Donnie Darko" -> Seq(Hit(TmdbId(141), "Donnie Darko", None, Some(2001), 30)))
    thePoint {
      PinnedGateMeasures.titleSearch(l, TmdbId(141), answers.get) shouldBe None
    }
  }

  "the pinned gate's director relation" should "stay frozen while the resolver's reads a name in any order and splitting" in {
    // The resolver's director relation moves in shadow; the live gate measures with its own frozen
    // one, which knows only the categories its pinned artefact was fitted on.
    val gateCategories = Set("same_person", "shared_name", "different", "incomparable")
    thePoint {
      IdentityMeasures.directorRelation(Seq("Jungjae HA"), Seq("Ha Jung-jae")) shouldBe Category("same_person")
      PinnedGateMeasures.directorRelation(Seq("Jungjae HA"), Seq("Ha Jung-jae")) shouldBe Category("different")
      IdentityCalibration.ratingGate.scopes.values.flatMap(_.signals.get("director")).flatMap(_.categories.keySet).toSet should be (gateCategories)
    }
  }

  "a learned cannot-link" should "never fire on missing evidence" in {
    val rule = IdentityCalibration.Condition("director", in = Seq("different"))
    thePoint {
      rule.holds(Map("director" -> Missing("listing"))) shouldBe false
      rule.holds(Map("director" -> Category("different"))) shouldBe true
      IdentityCalibration.Condition("year.distance", atLeast = Some(6)).holds(Map("year.distance" -> Number(7))) shouldBe true
      IdentityCalibration.Condition("year.distance", atLeast = Some(6)).holds(Map("year.distance" -> Missing("film"))) shouldBe false
    }
  }

  "a learned cannot-link on the runtime gap" should "read the size of the signed runtime.delta, either way" in {
    // The listing-film runtime.delta is signed; a veto learned on how far off a venue's runtime is reads its size.
    val gap = IdentityCalibration.Condition(IdentityMeasures.RuntimeGap, atLeast = Some(30))
    thePoint {
      gap.holds(Map("runtime.delta" -> Number(-40))) shouldBe true
      gap.holds(Map("runtime.delta" -> Number(40))) shouldBe true
      gap.holds(Map("runtime.delta" -> Number(-10))) shouldBe false
      gap.holds(Map("runtime.delta" -> Missing("listing"))) shouldBe false
      IdentityMeasures.ruleMeasure(Map("runtime.delta" -> Number(-12)), IdentityMeasures.RuntimeGap) shouldBe Some(Number(12))
    }
  }

  // The evidence a trace keeps is digested, and a trace is rewritten when its digest moves: rendered as the
  // raw count, `venues.corroborating=571` became `=570` as one venue's listing came and went, and ~8% of the
  // US traces were rewritten every tick for a weight that never moved.
  "a trace's evidence" should "name a counted measure by the bin its weight comes from, not the raw count" in {
    def lines(venues: Int) = model.evidence(ListingFilm,
      IdentityMeasures.listingFilm(itEndsWithUs, itEndsWithUsFilm, searchRank = None, rivals = 0, corroboratingVenues = venues))
    val (some, more) = (lines(570), lines(571))
    thePoint {
      some.exists(_.startsWith("venues.corroborating=")) shouldBe true
      some shouldBe more
      some.mkString(" ") should not include "570"
    }
  }
}
