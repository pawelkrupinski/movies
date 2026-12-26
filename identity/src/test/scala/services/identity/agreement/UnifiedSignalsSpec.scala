package services.identity.agreement

import models.{Cinema, City, Country, KinoMuza, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, IdentityResolver}
import services.identity.measures.{DecisionTrace, Evidence, Film, Listing, ResolverDecision}
import services.identity.measures.Measure
import services.identity.vocabulary.{CatalogueId, CatalogueSources, ScreeningDays, VoterFamily}

/** The signals of the unified evidence model one by one: each present where the evidence says it and absent where it
 *  does not, over clusters of two listings, films, nodes and records, where a reading of "some" is told from one of "all". */
class UnifiedSignalsSpec extends AnyFlatSpec with Matchers {
  import UnifiedEvidence.*

  private def film(title: String, year: Int, director: String, imdb: Int) =
    Film(title, year = Some(year), runtime = Some(100), directors = Some(Seq(director)), imdbNumber = imdb)
  private val klondike  = film("Klondike", 2022, "Maryna Er Gorbach", imdb = 16315948)
  private val namesake = film("Klondike", 1932, "Phil Rosen", imdb = 22873)

  private def own(venue: models.Cinema = KinoMuza, title: String = "Klondike"): Listing =
    FilmTable.listing(venue, title, year = Some(2022), director = Some("Maryna Er Gorbach"))
  private def bare(venue: models.Cinema = KinoMuza, title: String = "Klondike"): Listing = FilmTable.listing(venue, title)
  private def candidate(id: Int, f: Film, p: Double = 0.3, denied: Boolean = false, rank: Option[Int] = Some(1), beside: Option[TmdbId] = None,
                        season: Boolean = false, house: Boolean = false, namesIt: Boolean = true,
                        measures: Map[String, Measure] = Map.empty) =
    IdentityResolver.CandidateEvidence(TmdbId(id), f, p, rank, denied, titleNamesIt = namesIt, seasonProduction = season, houseProduction = house,
      releasedBeside = beside, measures = measures)
  private def nodeOf(listings: Seq[Listing], candidates: IdentityResolver.CandidateEvidence*) =
    IdentityResolver.NodeEvidence(listings.map(_.key), candidates)
  private def noMatch(listings: Seq[Listing], leaning: Option[Int] = None, best: Option[Int] = None, trace: DecisionTrace = DecisionTrace.Empty) =
    ResolverDecision(listings.map(_.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil,
      leaning = leaning.map(id => ResolverDecision.Leaning(TmdbId(id), 0)), candidate = best.map(id => ResolverDecision.Leaning(TmdbId(id), 0)))(trace)
  private def signals(listings: Seq[Listing], nodes: Seq[IdentityResolver.NodeEvidence], verdicts: Seq[FamilyVerdict] = Nil,
                      decision: Option[ResolverDecision] = None, posters: Seq[Map[TmdbId, Option[Int]]] = Nil, stated: Seq[Listing] = Nil,
                      measured: Boolean = false, undated: Option[TmdbId => Boolean] = None): Map[String, Map[String, Double]] =
    val cluster = ClusterEvidence(listings, decision.getOrElse(noMatch(listings)), nodes, verdicts, posters, _ => None, thisYear = 2026, stated = stated,
      measured = Option.when(measured)(Evidence.of(_, None).measured))
    contenders(undated.fold(cluster)(waiting => cluster.copy(undated = waiting))).map(c => c.film -> c.signals).toMap
  private def took(family: VoterFamily, record: SourceRecord) = FamilyTook(FamilyPick(family, "x", record))
  private def recordOf(f: Film, ids: Map[String, String]) = SourceRecord(f.copy(imdbNumber = 0), ids)
  private val klondikeRecord = recordOf(klondike, Map("imdb" -> "tt16315948"))

  "the calibrated probability" should "be its log-odds clamped at the ends and rounded to a quarter" in {
    (logit(0.3), logit(0.5), logit(1.0), logit(0.0)) shouldBe ((-0.75, 0.0, 9.25, -9.25))
  }

  "the guards a contender trips" should "be none for a film a model rule took, whatever one rule or all of them fire" in {
    def tripped(features: (String, Double)*) = vetoes(features.toMap.withDefaultValue(0.0))
    tripped("rule.title" -> 1.0, "stage.work" -> 1.0) shouldBe Nil
    tripped("rule.title" -> -1.0, "stage.work" -> 1.0) shouldBe Seq("stage.work")
    tripped("stage.work" -> 1.0, "title.namesNone" -> -1.0, "bill.piece" -> 0.0) shouldBe Seq("stage.work", "title.namesNone")
  }

  "a contender" should "stand where any one node left it undenied, and be denied by some where any one denied it" in {
    val listings = Seq(own(KinoMuza), own(Multikino))
    val found = signals(listings, Seq(nodeOf(listings.take(1), candidate(913760, klondike, denied = true)), nodeOf(listings.drop(1), candidate(913760, klondike))))
    found.keySet shouldBe Set("tmdb:913760")
    found("tmdb:913760").get("model.deniedBySome") shouldBe Some(1.0)
    signals(listings, Seq(nodeOf(listings, candidate(913760, klondike)))).apply("tmdb:913760").get("model.deniedBySome") shouldBe None
  }

  it should "carry the model's lean and best candidate only for the film they name, and none for a film no TMDB record holds" in {
    val record = took(VoterFamily.Imdb, recordOf(namesake, Map("imdb" -> "tt0022873")))
    val found = signals(Seq(own()), Seq(nodeOf(Seq(own()), candidate(913760, klondike))), Seq(record), Some(noMatch(Seq(own()), Some(913760), Some(913760))))
    (found("tmdb:913760").get("model.lean"), found("tmdb:913760").get("model.best")) shouldBe ((Some(1.0), Some(1.0)))
    (found("imdb:tt0022873").get("model.lean"), found("imdb:tt0022873").get("model.best")) shouldBe ((None, None))
    signals(Seq(own()), Seq(nodeOf(Seq(own()), candidate(913760, klondike)))).apply("tmdb:913760").keySet should not contain atLeastOneOf ("model.lean", "model.best")
  }

  it should "carry a production signal only where an undenied candidate of it is one" in {
    val record = took(VoterFamily.Imdb, recordOf(namesake, Map("imdb" -> "tt0022873")))
    val listings = Seq(own())
    val found = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike, season = true), candidate(913760, klondike, house = true))), Seq(record))
    (found("tmdb:913760").get("production.season"), found("tmdb:913760").get("production.house")) shouldBe ((Some(1.0), Some(1.0)))
    found("imdb:tt0022873").keySet should not contain atLeastOneOf ("production.season", "production.house")
    signals(listings, Seq(nodeOf(listings, candidate(913760, klondike)))).apply("tmdb:913760").keySet should not contain atLeastOneOf ("production.season", "production.house")
  }

  it should "read the venue's facts as the listings state them, a feed's from the stated listings beside" in {
    val feed = Seq(bare())
    val nodes = Seq(nodeOf(feed, candidate(913760, klondike)))
    signals(feed, nodes).apply("tmdb:913760").get("listing.facts") shouldBe None
    signals(feed, nodes, stated = Seq(own())).apply("tmdb:913760").get("listing.facts") shouldBe Some(1.0)
  }

  it should "carry the agreement's quorum only where the model took no film, and by the TMDB id the agreed record links" in {
    val listings = Seq(own())
    val three = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(took(_, klondikeRecord))
    val nodes = Seq(nodeOf(listings, candidate(913760, klondike)))
    val matched = ResolverDecision(listings.map(_.key), Some(TmdbId(913760)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
    signals(listings, nodes, three, Some(matched))("tmdb:913760").get("agreement.quorum") shouldBe None
    signals(listings, nodes, three)("tmdb:913760").get("agreement.quorum") shouldBe Some(1.0)
    // an agreed record linking another film's TMDB id and this one's IMDb id agrees on the other film
    val linking = three.map(_.copy(pick = three.head.pick.map(_.copy(record = recordOf(klondike, Map("imdb" -> "tt16315948", "tmdb" -> "52000"))))))
    val both = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike), candidate(52000, namesake))), linking.map(v => v.copy(pick = v.pick.map(_.copy(family = v.family)))))
    (both("tmdb:913760").get("agreement.quorum"), both("tmdb:52000").get("agreement.quorum")) shouldBe ((None, Some(1.0)))
  }

  it should "join a film database's records to a candidate when any one of them joins it, the others joined by an id of theirs" in {
    val listings = Seq(own())
    val byImdb   = took(VoterFamily.Imdb, recordOf(klondike, Map("imdb" -> "tt16315948", "rt" -> "klondike_2022")))
    val byReview = took(VoterFamily.RottenTomatoes, SourceRecord(Film("Quite Another Title", year = Some(1999)), Map("rt" -> "klondike_2022")))
    signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), Seq(byImdb, byReview)).keySet shouldBe Set("tmdb:913760")
  }

  it should "carry no poster vote and no broadcast take where there is none" in {
    val listings = Seq(own())
    signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))))("tmdb:913760").keySet should not contain atLeastOneOf ("poster.vote", "broadcast.take")
  }

  it should "take the record its screenings' day names for the broadcast, whether or not another record of it has no day yet" in {
    val met  = Film("The Metropolitan Opera 2026/27: Samson et Dalila", year = Some(2026), released = Some(java.time.LocalDate.of(2026, 12, 5)))
    val none = met.copy(released = None)
    val day  = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 12, 5)))
    val dated = FilmTable.listing(Multikino, "Samson i Dalila").copy(screenings = day)
    val undated = FilmTable.listing(KinoMuza, "Samson i Dalila")
    def found(listings: Seq[Listing], waiting: Option[TmdbId => Boolean] = None) =
      signals(listings, Seq(nodeOf(listings, candidate(1, met), candidate(2, none))), measured = true, undated = waiting)
    found(Seq(dated))("tmdb:1").get("broadcast.take") shouldBe Some(1.0)
    found(Seq(dated, undated))("tmdb:1").get("broadcast.take") shouldBe Some(1.0)
    found(Seq(dated), Some(_ == TmdbId(2)))("tmdb:1").get("broadcast.take") shouldBe None
    found(Seq(undated))("tmdb:1").get("broadcast.take") shouldBe None
    signals(Seq(dated), Seq(nodeOf(Seq(dated), candidate(1, met))))("tmdb:1").get("broadcast.take") shouldBe None
  }

  it should "carry the catalogue's id only where a listing's catalogue id is the very one a family's take of the film holds" in {
    val record = recordOf(klondike, Map("imdb" -> "tt16315948"))
    def pick(family: VoterFamily, id: String) = FamilyVerdict(family, Some(FamilyPick(family, id, record)))
    def catalogued(ids: CatalogueId*) = own().copy(catalogueIds = ids)
    def found(listings: Seq[Listing], verdicts: Seq[FamilyVerdict]) =
      signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), verdicts)("tmdb:913760").get("listing.catalogue")
    val imdbId = pick(VoterFamily.Imdb, "tt16315948")
    found(Seq(catalogued(CatalogueId("imdb", "tt16315948"))), Seq(imdbId)) shouldBe Some(1.0)
    found(Seq(own(), catalogued(CatalogueId("imdb", "tt16315948"))), Seq(imdbId)) shouldBe Some(1.0)
    found(Seq(catalogued(CatalogueId("imdb", "tt1"), CatalogueId("imdb", "tt16315948"))), Seq(imdbId)) shouldBe Some(1.0)
    found(Seq(catalogued(CatalogueId("imdb", "tt16315948"))), Seq(FamilyVerdict(VoterFamily.Imdb, None), imdbId)) shouldBe Some(1.0)
    found(Seq(catalogued(CatalogueId("imdb", "tt16315948"))), Seq(pick(VoterFamily.Wiki, "tt16315948"))) shouldBe None
    found(Seq(catalogued(CatalogueId("imdb", "tt16315948"))), Seq(pick(VoterFamily.Imdb, "tt9"))) shouldBe None
    found(Seq(catalogued(CatalogueId("imdb", "tt16315948"))), Seq(FamilyVerdict(VoterFamily.Imdb, None))) shouldBe None
  }

  it should "read a stage work, a certificate and a billing of several works from any one of its listings" in {
    val opera = bare(Multikino, "The Metropolitan Opera: Macbeth")
    signals(Seq(opera, bare()), Seq(nodeOf(Seq(bare()), candidate(913760, klondike))))("tmdb:913760").get("stage.work") shouldBe Some(1.0)
    signals(Seq(bare(), bare(Multikino)), Seq(nodeOf(Seq(bare()), candidate(913760, klondike))))("tmdb:913760").get("stage.work") shouldBe None
    // a UK venue rating a film PG that TMDB records as an 18 there
    val uk = Cinema.all.find(c => City.forCinema(c).exists(_.country == Country.UnitedKingdom)).get
    val rated = Film("Obsession", year = Some(2026), certificates = Some("GB=18"))
    def certified(venue: Cinema, certificate: String) =
      Listing(venue, models.ListingKey.Published(venue.displayName, "Obsession", None, Nil), "Obsession", "Obsession", "Obsession", None, Nil, Some(96), None, None,
        certificate = Some(certificate))
    def below(listings: Listing*) = signals(listings, Seq(nodeOf(listings, candidate(1, rated))))("tmdb:1").get("listing.certifiedBelow")
    below(certified(uk, "PG")) shouldBe Some(1.0)
    below(certified(uk, "PG"), certified(uk, "18")) shouldBe Some(1.0)
    below(certified(uk, "18")) shouldBe None
    // a billing of two works beside the film
    val double = bare(KinoMuza, "Klondike + Dune")
    def several(listings: Listing*) = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))))("tmdb:913760").get("bill.several")
    several(double, bare()) shouldBe Some(1.0)
    several(bare(), bare(Multikino)) shouldBe None
  }

  it should "read another edition than the title numbers from any one of its listings" in {
    val worlds = Film("League of Legends Worlds25", year = Some(2025))
    def edition(listings: Listing*) = signals(listings, Seq(nodeOf(listings, candidate(1, worlds))))("tmdb:1").get("edition.apart")
    edition(bare(KinoMuza, "League of Legends Worlds 26"), bare(Multikino, "League of Legends Worlds 25")) shouldBe Some(1.0)
    edition(bare(KinoMuza, "League of Legends Worlds 25"), bare(Multikino, "League of Legends Worlds 25")) shouldBe None
  }

  it should "read where a venue poster's nearest distance falls: a match to the vote's bits, near to the veto's, beyond neither" in {
    val listings = Seq(own())
    def posted(bits: Int, takers: Int = 0) = {
      val verdicts = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).take(takers).map(took(_, klondikeRecord))
      signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), verdicts, posters = Seq(Map(TmdbId(913760) -> Some(bits))))("tmdb:913760")
    }
    def band(bits: Int) = {
      val s = posted(bits)
      (s.contains("poster.match"), s.contains("poster.near"))
    }
    (band(3), band(4), band(5), band(8), band(9)) shouldBe (((true, false), (true, false), (false, true), (false, true), (false, false)))
    posted(4, takers = 2).get("and.posterTakers") shouldBe Some(2.0)
    posted(5, takers = 2).get("and.posterTakers") shouldBe None
    // a poster naming another candidate nearer than the veto's bits is against the film
    val others = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike), candidate(52000, namesake))),
      posters = Seq(Map(TmdbId(913760) -> Some(20), TmdbId(52000) -> Some(8))))
    (others("tmdb:913760").get("poster.otherMatches"), others("tmdb:52000").get("poster.otherMatches")) shouldBe ((Some(1.0), None))
    signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))))("tmdb:913760").get("poster.otherMatches") shouldBe None
  }

  it should "count the families taking it, the dissent against it and the takers a signal holds for" in {
    val listings = Seq(own())
    val nodes    = Seq(nodeOf(listings, candidate(913760, klondike)))
    val other    = recordOf(namesake, Map("imdb" -> "tt0022873"))
    def counted(takers: Int, dissenting: Int) = {
      val families = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes, VoterFamily.Metacritic)
      val verdicts = families.take(takers).map(took(_, klondikeRecord)) ++ families.drop(takers).take(dissenting).map(took(_, other))
      signals(listings, nodes, verdicts)("tmdb:913760")
    }
    (counted(1, 0).get("count.takers2"), counted(2, 0).get("count.takers2"), counted(3, 0).get("count.takers2")) shouldBe ((None, Some(1.0), Some(1.0)))
    (counted(2, 0).get("count.takers3"), counted(3, 0).get("count.takers3")) shouldBe ((None, Some(1.0)))
    counted(2, 0).get("and.takersNoDissent") shouldBe Some(2.0)
    counted(2, 1).get("and.takersNoDissent") shouldBe None
    counted(1, 2).get("count.takersLessDissent") shouldBe None
    counted(3, 1).get("count.takersLessDissent") shouldBe Some(2.0)
  }

  it should "be a current family pick where two take it, one of them a film database, and it is released this year or last" in {
    val listings = Seq(own())
    val nodes    = Seq(nodeOf(listings, candidate(913760, klondike.copy(year = Some(2026)))))
    val record   = recordOf(klondike.copy(year = Some(2026)), Map("imdb" -> "tt16315948"))
    def current(families: VoterFamily*) = signals(listings, nodes, families.map(took(_, record)))("tmdb:913760").get("families.current")
    current(VoterFamily.Imdb, VoterFamily.Wiki) shouldBe Some(1.0)
    current(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb) shouldBe Some(1.0)
    current(VoterFamily.Imdb) shouldBe None
    current(VoterFamily.RottenTomatoes, VoterFamily.Metacritic) shouldBe None
  }

  it should "credit its director where every credited listing's director is one a record of it credits" in {
    val a = FilmTable.listing(KinoMuza, "Klondike", director = Some("Maryna Er Gorbach"))
    val b = FilmTable.listing(Multikino, "Klondike", director = Some("Someone Else"))
    val record  = recordOf(klondike, Map("imdb" -> "tt16315948"))
    val uncredited = recordOf(klondike.copy(directors = None), Map("imdb" -> "tt16315948", "rt" -> "klondike"))
    def credited(listings: Seq[Listing], records: SourceRecord*) = {
      val verdicts = records.zip(Seq(VoterFamily.Imdb, VoterFamily.RottenTomatoes)).map { case (r, f) => took(f, r) }
      signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), verdicts)("tmdb:913760").get("family.director")
    }
    credited(Seq(a), record) shouldBe Some(1.0)
    credited(Seq(a), record, uncredited) shouldBe Some(1.0)
    credited(Seq(a, b), record) shouldBe None
    credited(Seq(bare()), record) shouldBe None
    // a listing crediting nobody is no credit to match
    credited(Seq(a, bare(Multikino)), record) shouldBe Some(1.0)
  }

  it should "be vetoed above where a node's search ranked first a namesake the release veto took out beside it" in {
    val listings = Seq(own(), own(Multikino))
    def vetoed(nodes: IdentityResolver.NodeEvidence*) = signals(listings, nodes)("tmdb:913760").get("model.vetoedAbove")
    val mine = candidate(913760, klondike)
    vetoed(nodeOf(listings, mine, candidate(52000, namesake, beside = Some(TmdbId(913760))))) shouldBe Some(1.0)
    vetoed(nodeOf(listings.take(1), mine), nodeOf(listings.drop(1), mine, candidate(52000, namesake, beside = Some(TmdbId(913760))))) shouldBe Some(1.0)
    vetoed(nodeOf(listings, mine, candidate(52000, namesake, rank = Some(2), beside = Some(TmdbId(913760))))) shouldBe None
    vetoed(nodeOf(listings, mine, candidate(52000, namesake))) shouldBe None
    vetoed(nodeOf(listings, candidate(913760, klondike, beside = Some(TmdbId(52000))))) shouldBe None
    // a namesake ranked first in a node that holds none of this film vetoes nothing above it; nor above a film no TMDB record holds
    vetoed(nodeOf(listings.take(1), mine), nodeOf(listings.drop(1), candidate(52000, namesake, beside = Some(TmdbId(913760))))) shouldBe None
    val imdbOnly = took(VoterFamily.Imdb, recordOf(film("Klondike", 1999, "Someone", imdb = 99999), Map("imdb" -> "tt0099999")))
    signals(listings, Seq(nodeOf(listings, mine, candidate(52000, namesake, beside = Some(TmdbId(913760))))), Seq(imdbOnly))("imdb:tt0099999")
      .get("model.vetoedAbove") shouldBe None
  }

  it should "carry no poster signal where no poster names it" in {
    val listings = Seq(own())
    val s = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), Seq(took(VoterFamily.Imdb, klondikeRecord)))("tmdb:913760")
    s.keySet should not contain atLeastOneOf ("poster.match", "poster.near", "and.posterTakers")
    // exactly at the vote's bits the takers count, one bit under it too
    def posted(bits: Int) = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), Seq(took(VoterFamily.Imdb, klondikeRecord)),
      posters = Seq(Map(TmdbId(913760) -> Some(bits))))("tmdb:913760").get("and.posterTakers")
    (posted(3), posted(4), posted(5)) shouldBe ((Some(1.0), Some(1.0), None))
  }

  it should "count a third and a fourth family as it counts the second" in {
    val listings = Seq(own())
    def counted(takers: Int) = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))),
      Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes).take(takers).map(took(_, klondikeRecord)))("tmdb:913760")
    (counted(3).get("count.takers3"), counted(4).get("count.takers3")) shouldBe ((Some(1.0), Some(1.0)))
  }

  it should "lean only for a family that weighed it and took none" in {
    val listings = Seq(own())
    def leaning(verdicts: FamilyVerdict*) = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), verdicts)("tmdb:913760")
    val toIt = Some(klondikeRecord)
    val s = leaning(FamilyVerdict(VoterFamily.Wiki, None, leaning = toIt))
    (s.get("family.wiki.leans"), s.get("count.leaning"), s.get("family.imdb.leans")) shouldBe ((Some(1.0), Some(1.0), None))
    leaning(FamilyVerdict(VoterFamily.Imdb, Some(FamilyPick(VoterFamily.Imdb, "x", klondikeRecord)), leaning = toIt)).get("family.imdb.leans") shouldBe None
    leaning(FamilyVerdict(VoterFamily.Imdb, None)).get("count.leaning") shouldBe None
    leaning(FamilyVerdict(VoterFamily.Imdb, None, leaning = Some(recordOf(namesake, Map("imdb" -> "tt0022873"))))).get("count.leaning") shouldBe None
  }

  it should "read dissent and the title's naming only where every listing names the film" in {
    val named = bare(KinoMuza, "Klondike")
    val other = bare(Multikino, "Something Else")
    def read(listings: Seq[Listing], verdicts: FamilyVerdict*) = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), verdicts)("tmdb:913760")
    val dissenting = took(VoterFamily.Imdb, recordOf(namesake, Map("imdb" -> "tt0022873")))
    read(Seq(named), dissenting).get("family.dissent") shouldBe Some(1.0)
    read(Seq(named, other), dissenting).get("family.dissent") shouldBe None
    read(Seq(named), FamilyVerdict(VoterFamily.Imdb, None)).get("family.dissent") shouldBe None
    read(Seq(named)).get("title.namesIt") shouldBe Some(1.0)
    read(Seq(named, other)).get("title.namesIt") shouldBe None
  }

  it should "be no current film where its records state no year" in {
    val listings = Seq(own())
    val found = signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))), Seq(took(VoterFamily.Imdb, recordOf(namesake.copy(year = None), Map("imdb" -> "tt0022873")))))
    found("imdb:tt0022873").get("film.current") shouldBe None
    found("tmdb:913760").get("film.current") shouldBe None
  }

  "venues.current" should "count the venues a denial leaves, and not stand where another current film is open to fewer than three" in {
    val venues = Cinema.all.take(4)
    val rival   = film("Klondike", 2025, "Phil Rosen", imdb = 22873)
    val older   = film("Klondike", 1999, "Phil Rosen", imdb = 22874)
    // `venues` listings, each venue's node holding its own candidates: `deniedAt` of them deny the rival
    def standing(count: Int, deniedAt: Int, other: Film) = {
      val listings = venues.take(count).map(venue => own(venue))
      val nodes = listings.zipWithIndex.map { case (listing, i) =>
        nodeOf(Seq(listing), candidate(1, klondike.copy(year = Some(2026))), candidate(2, other, denied = i < deniedAt))
      }
      signals(listings, nodes)("tmdb:1").get("venues.current")
    }
    standing(3, 0, rival) shouldBe Some(1.0)  // the rival is open to three too: no rival of fewer than three
    standing(3, 1, rival) shouldBe None  // open to two
    standing(4, 1, rival) shouldBe Some(1.0)  // open to three of four
    standing(3, 3, rival) shouldBe Some(1.0)  // a rival every venue denies is no contender
    standing(3, 1, older) shouldBe Some(1.0)  // an older film is no current rival
    standing(2, 0, older) shouldBe None  // two venues bill too few
    standing(4, 0, older) shouldBe Some(1.0)
    // a node holding the film beside another candidate still denies the film where it denies it
    val listings = venues.take(3).map(venue => own(venue))
    val denying = listings.map(listing => nodeOf(Seq(listing), candidate(1, klondike.copy(year = Some(2026)), denied = listing == listings.head), candidate(3, older)))
    signals(listings, denying)("tmdb:1").get("venues.current") shouldBe None
  }

  "a film database's take the venue's feed links" should "stand unless the year the feed copied denied the title's first hit" in {
    val dreyer = film("Michael", 1924, "Carl Theodor Dreyer", imdb = 15136)
    val biopic = film("Michael", 2026, "Antoine Fuqua", imdb = 11378946)
    val feed   = FilmTable.listing(KinoMuza, "ATMOS: Michael", year = Some(1924)).copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "55587m")))
    val denial = Map("year.delta" -> Measure.Number(-102))
    def stands(first: IdentityResolver.CandidateEvidence, listings: Seq[Listing] = Seq(feed), linkedTo: Film = dreyer) =
      signals(listings, Seq(nodeOf(listings, first, candidate(55587, linkedTo, rank = Some(10)))),
        Seq(took(VoterFamily.Filmweb, recordOf(linkedTo, Map.empty))))("tmdb:55587").get("family.feedLink")
    val firstHit = candidate(936075, biopic, denied = true, measures = denial)
    stands(firstHit) shouldBe None
    // one condition of the first hit's denial short, each alone
    stands(firstHit.copy(rank = Some(2))) shouldBe Some(1.0)
    stands(firstHit.copy(denied = false)) shouldBe Some(1.0)
    stands(firstHit.copy(titleNamesIt = false)) shouldBe Some(1.0)
    stands(firstHit.copy(film = biopic.copy(year = Some(2024)))) shouldBe Some(1.0)
    stands(firstHit.copy(film = biopic.copy(year = None))) shouldBe Some(1.0)
    stands(firstHit.copy(measures = Map("year.delta" -> Measure.Missing("none")))) shouldBe Some(1.0)
    stands(firstHit.copy(film = biopic.copy(year = Some(2025)))) shouldBe None  // last year is current still
    // a venue stating its own year is the year's own claim, not the feed's copy
    stands(firstHit, Seq(feed, FilmTable.listing(Multikino, "Michael", year = Some(1924)))) shouldBe Some(1.0)
    // the denied first hit being the very film the feed links, or one of an equal year, denies it nothing
    stands(candidate(55587, dreyer, denied = true, measures = denial)) shouldBe Some(1.0)
    stands(firstHit.copy(film = biopic.copy(year = Some(2026))), linkedTo = dreyer.copy(year = Some(2026))) shouldBe Some(1.0)
  }

  "a model's rules a no-match's trace names" should "lend nothing where the model decided its members apart" in {
    val listings = Seq(own())
    val accepted = DecisionTrace.Node(Some("directors-title"), Nil, Nil, candidate = Some(TmdbId(913760)))
    def ruled(vetoed: Option[DecisionTrace.Veto]) = {
      val trace = DecisionTrace(None, vetoed, Map(listings.head.key -> accepted))
      signals(listings, Seq(nodeOf(listings, candidate(913760, klondike))),
        decision = Some(noMatch(listings, trace = trace)))("tmdb:913760").get("rule.director")
    }
    ruled(None) shouldBe Some(1.0)
    ruled(Some(DecisionTrace.Veto(DecisionTrace.BillsBoth, None))) shouldBe None
  }

  "a rule that filled a contender" should "explain itself by its signals, those not a plain one carrying their value, and the cast named" in {
    val rules = UnifiedRules("v", Seq("stage.work", "bill.several"), Seq("model.lean"))
    val plain = Contender("tmdb:1", Some(TmdbId(1)), None, "Klondike (2022)", Map.empty, Map("model.lean" -> 1.0, "count.takers" -> 2.0))
    rules.explain(plain, "model.lean") shouldBe
      "filled by model.lean: 'Klondike (2022)' tmdb:1 — guards passed: stage.work, bill.several; signals: count.takers=2.00, model.lean"
    rules.explain(plain.copy(castNamed = Seq("A B", "C D")), "model.lean") should endWith ("model.lean; the venue's own text names its cast A B, C D")
  }
}
