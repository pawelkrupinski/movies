package services.identity.agreement

import org.scalatest.exceptions.TestFailedException
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import models.{Cinema, City, Country, KinoMuza}
import services.identity.measures.{Film, Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, CatalogueAnswers, CatalogueHit, CatalogueId, PosterHash, ScreeningDays, VoterFamily}
import services.identity.{FilmTable, IdentityCalibration, IdentityLookups, ModelResolution}
import services.movies.SingleCountryNormalizer
import tools.costs.{AllocationMeter, PerformanceBudget, PerformanceBudgets}

import HeldFamilyAnswers.silent

/** THE ALLOCATION GUARDS of the agreement decisions decided in rounds (docs/design/resolver-answer-snapshot.md, stage 4b).
 *  On 2026-12-03 a refactor made each TMDB search and record a round of its own, every round parsing every hit before it
 *  again: an agreement apply allocated 105 MB where it had 26, and only a manual profile saw it. Each family of round keys
 *  has a scenario here -- the stage applied over a fixed fixture of [[RoundAllocationBudgetsSpec.Clusters]] clusters, the
 *  allocation of the applying thread held to its [[PerformanceBudgets]] row -- and each row is proved by the same work done
 *  twice, which must fail it. `RoundKeyBudgetCoverageSpec` (worker) requires every key shape of the agreement package to be
 *  named in [[RoundAllocationBudgetsSpec.Covers]], so a new round shape has a budget before it has a caller. */
class RoundAllocationBudgetsSpec extends AnyFlatSpec with Matchers {
  import RoundAllocationBudgetsSpec.*

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val venues: Seq[Cinema] =
    Cinema.all.filter(c => City.forCinema(c).exists(_.country == Country.Poland)).take(Clusters * 3)
  private val tmdbFilm = 913760

  /** What `stage` decides for `groups` (each its own cluster, with the film the model took for it), at `version`. */
  private def decide(stage: AgreementStage, groups: Seq[(Seq[Listing], Option[Int])], version: Long = 1L): Seq[ResolverDecision] = {
    val model = ModelResolution.of(groups.map { case (listings, film) =>
      ResolverDecision(listings.map(_.key), film, if (film.isDefined) 0.9 else 0.4,
        if (film.isDefined) ResolverDecision.Basis.OwnMatch else ResolverDecision.Basis.BelowThreshold, Nil)() }*)
    stage.apply(model, groups.flatMap(_._1).map(l => l.key -> l).toMap.get, version).decisions
  }
  private def single(title: String, year: Option[Int]) = venues.take(Clusters).map(v => Seq(FilmTable.listing(v, title, year)) -> Option.empty[Int])

  private def agreeing(rtAnswered: Boolean = true): Map[VoterFamily, FamilyAnswers] = {
    val klondike = Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None)
    Map(
      VoterFamily.Imdb           -> new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> SourceRecord(klondike, Map("imdb" -> "tt16315948")))),
      VoterFamily.Wiki           -> new HeldFamilyAnswers(VoterFamily.Wiki, Map("Q1" -> SourceRecord(klondike, Map("imdb" -> "tt16315948")))),
      VoterFamily.Filmweb        -> new HeldFamilyAnswers(VoterFamily.Filmweb, Map("880000" -> SourceRecord(klondike))),
      VoterFamily.RottenTomatoes -> new HeldFamilyAnswers(VoterFamily.RottenTomatoes, Map("klondike_2022" -> SourceRecord(klondike)), unanswered = !rtAnswered))
  }
  private val klondikeFind: String => Answer[Option[Int]] = imdb => Answer.Known(Option.when(imdb == "tt16315948")(tmdbFilm))

  private def stage(families: Map[VoterFamily, FamilyAnswers], lookups: IdentityLookups = NoVenueDetails, tmdbOf: String => Answer[Option[Int]] = _ => Answer.Known(None),
                    tmdb: Option[IdentityLookups] = None, posters: services.identity.vocabulary.PosterAnswers = services.identity.vocabulary.PosterAnswers.Silent,
                    catalogue: CatalogueAnswers = CatalogueAnswers.Silent, rules: services.identity.agreement.UnifiedRules = services.identity.agreement.UnifiedRules.resolver,
                    askNow: AgreementStage.AskNow = AgreementStage.AskNow.Never, changes: AnswerChanges = AnswerChanges.Unknown) =
    AgreementStageFixture(families, lookups, normalizer, IdentityCalibration.resolver, tmdbOf, new InMemoryAgreementVerdicts,
      clock = _root_.tools.SpecClock.Pinned, tmdb = tmdb, posters = posters, catalogue = catalogue, rules = rules, askNow = askNow, changes = changes,
      correctionsPerApply = Clusters, correctionPostersAtOnce = Clusters)

  // ── the scenarios: what each decision family reads in rounds, over a fixed fixture ─────────────────────────────

  /** Cluster verdicts and the families' resolves under them: 100 clusters of one title the four families agree on, the
   *  first apply (nothing kept), each verdict a few rounds over the families' searches, records and TMDB's find. */
  private def verdicts() = {
    val groups = single("Klondike", Some(2022))
    val s      = stage(agreeing(), tmdbOf = klondikeFind)
    () => decide(s, groups)
  }

  /** The fill: 33 clusters of three venues' billing of one title only IMDb holds, the selected fill rule taking it
   *  (US "SEVENTEEN World Tour" x391's shape), each read through TMDB's records and the venues' pages as keys. */
  private def fill() = {
    val tour    = Film("Seventeen World Tour (New_)", None, Nil, Some(2026), None, None, None, None)
    val imdb    = Map[VoterFamily, FamilyAnswers](VoterFamily.Imdb -> new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt46658626" -> SourceRecord(tour, Map("imdb" -> "tt46658626"))))) ++
      Seq(VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes).map(family => family -> (new HeldFamilyAnswers(family, Map.empty): FamilyAnswers))
    val rules   = services.identity.agreement.UnifiedRules("t", services.identity.agreement.UnifiedEvidence.Guards, Seq("venues.current"))
    val groups  = venues.take(Clusters / 3 * 3).grouped(3).map(wide => wide.map(FilmTable.listing(_, "SEVENTEEN World Tour 'NEW_'")) -> Option.empty[Int]).toSeq
    val s       = stage(imdb, tmdb = Some(NoVenueDetails), rules = rules)
    () => decide(s, groups)
  }

  private val venuePoster = "https://kino.example/lalka.jpg"
  private val shown       = PosterHash(0x5a5a5a5a5a5aL)
  private def near(bits: Int) = PosterHash(shown.bits ^ ((1L << bits) - 1))
  private val lalkas = new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 162), FilmTable.F(1002, "Lalka", 1968, "Wojciech Has", 159)), normalizer)
  private val day    = java.time.LocalDate.parse("2026-10-06")

  /** The venues' posters: 100 unmatched clusters whose poster matches one of two candidates, read as posters, TMDB's
   *  searches and records. */
  private def posters() = {
    val groups = venues.take(Clusters).map(v => Seq(FilmTable.listing(v, "Lalka").copy(poster = Some(venuePoster))) -> Option.empty[Int])
    val s      = stage(silent, lalkas, tmdb = Some(lalkas),
      posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(PosterHash(0L), near(3)), 1002 -> Seq(PosterHash(-1L)))))
    () => decide(s, groups)
  }

  /** The model's takes' corrections: 100 takes of "Lalka" (2026) that the venue posters and two families contradict,
   *  each read afresh as a correction's keys -- records, searches, posters, the families' verdicts. */
  private def corrections() = {
    val (s, groups) = correcting()
    () => decide(s, groups)
  }
  private def correcting(changes: AnswerChanges = AnswerChanges.Unknown, tmdb: IdentityLookups = lalkas) = {
    val has    = SourceRecord(Film("Lalka", None, Seq("The Doll"), Some(1968), Some(159), Some(Seq("Wojciech Has")), None, None), Map("tmdb" -> "1002"))
    val taking = silent ++ Seq(VoterFamily.Imdb, VoterFamily.Wiki).map(family => family -> (new HeldFamilyAnswers(family, Map("x" -> has)): FamilyAnswers))
    val groups = venues.take(Clusters).map(v =>
      Seq(FilmTable.listing(v, "Lalka").copy(poster = Some(venuePoster), screenings = ScreeningDays.of(Seq(day)))) -> Option(1001))
    (stage(taking, lalkas, tmdb = Some(tmdb), posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(PosterHash(-1L)), 1002 -> Seq(near(3)))),
      changes = changes), groups)
  }

  /** The catalogue: 100 unmatched clusters naming their film by a venue's catalogue id, mapped through Wikidata. */
  private def catalogue() = {
    val table  = new FilmTable(Seq(FilmTable.F(1318829, "Fantasy", 2025, "Kukla Kesterovic", 99)), normalizer)
    val id     = CatalogueId("webedia", "325279")
    val item   = SourceRecord(Film("Fantasy", None, Nil, Some(2025), None, Some(Seq("Kukla Kesting")), None),
      Map("wikidata" -> "Q135441923", "tmdb" -> "1318829", "imdb" -> "tt36112899"))
    val answers = new CatalogueAnswers {
      def linked(page: String): Answer[Seq[CatalogueId]]    = Answer.Unknown
      def mapped(of: CatalogueId): Answer[Seq[CatalogueHit]] = Answer.Known(Seq(CatalogueHit(Some("Q135441923"), Some(1318829), Some("tt36112899"), "Wikidata P1265")))
    }
    val families = VoterFamily.values.map(family => family -> (new HeldFamilyAnswers(family, if (family == VoterFamily.Wiki) Map("Q135441923" -> item) else Map.empty): FamilyAnswers)).toMap
    val groups = venues.take(Clusters).map(v => Seq(FilmTable.listing(v, "Fantasy", Some(2025)).copy(catalogueIds = Seq(id))) -> Option.empty[Int])
    val s      = stage(families, table, tmdbOf = Map("tt36112899" -> 1318829).get.andThen(Answer.Known(_)), tmdb = Some(table), catalogue = answers)
    () => decide(s, groups)
  }

  /** The inline asks: an apply past the first meeting 100 clusters of a new shape, each asked inline and read again with
   *  the answer filed, in the rounds of [[InlineAsker.askedInline]]. */
  private def inlineAsks() = {
    val answered = new java.util.concurrent.atomic.AtomicBoolean(false)
    val rt = new FamilyAnswers {
      val family: VoterFamily = VoterFamily.RottenTomatoes
      private val held = new HeldFamilyAnswers(family, Map("klondike_2022" -> SourceRecord(Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None))))
      def titled(text: String)     = if (answered.get) held.titled(text) else Answer.Unknown
      def directedBy(name: String) = if (answered.get) held.directedBy(name) else Answer.Unknown
      def record(id: String)       = if (answered.get) held.record(id) else Answer.Unknown
      override def fresh(question: String) = answered.get
    }
    val dune   = FilmTable.listing(KinoMuza, "Dune", year = Some(2021))
    val first  = Seq(Seq(dune) -> Option(438631))
    val s      = stage(agreeing() + (VoterFamily.RottenTomatoes -> rt), tmdbOf = klondikeFind, askNow = (_, _) => answered.set(true))
    decide(s, first)
    val groups = first ++ single("Klondike", Some(2022))
    () => decide(s, groups, version = 2L)
  }

  private final case class Scenario(name: String, budget: PerformanceBudget, prepare: () => () => Seq[ResolverDecision], right: Seq[ResolverDecision] => Boolean)

  private val scenarios = Seq(
    Scenario("cluster verdicts", PerformanceBudgets.AgreementClusterVerdictRounds, () => verdicts(), _.forall(_.film.contains(tmdbFilm))),
    Scenario("fill", PerformanceBudgets.AgreementFillRounds, () => fill(), _.forall(_.basis == ResolverDecision.Basis.Filled)),
    Scenario("posters", PerformanceBudgets.AgreementPosterRounds, () => posters(), _.forall(_.film.contains(1001))),
    Scenario("corrections", PerformanceBudgets.AgreementCorrectionRounds, () => corrections(), _.forall(_.basis == ResolverDecision.Basis.Corrected)),
    Scenario("catalogue", PerformanceBudgets.AgreementCatalogueRounds, () => catalogue(), _.forall(_.film.contains(1318829))),
    Scenario("inline asks", PerformanceBudgets.AgreementInlineAskRounds, () => inlineAsks(), _.drop(1).forall(_.film.contains(tmdbFilm))))

  private val spare = tools.TempDirectories.createFile("round-allocation-budgets", ".tsv")

  for (scenario <- scenarios) {
    s"the agreement's ${scenario.name} decided in rounds over $Clusters clusters" should "decide what it should, within its allocation budget" in {
      scenario.right(scenario.prepare()()) shouldBe true
      val bytes = AllocationMeter.medianFrom()(scenario.prepare())(_())
      info(scenario.budget.render(bytes))
      scenario.budget.check(bytes)
    }

    it should "fail its budget when the same work allocates twice as much" in {
      val doubled = AllocationMeter.medianFrom()((scenario.prepare(), scenario.prepare())) { case (one, other) => one(); other() }
      info(s"doubled: ${scenario.budget.render(doubled)}")
      PerformanceBudget.Report.isolated(spare) { a[TestFailedException] should be thrownBy scenario.budget.check(doubled) }
    }
  }

  // DE 2026-12-04 (R1, 3de988ed4d): serving each take asked what it waits on, and that compared every kept correction's
  // reads with the answers again on every apply -- a quiet tick 25 -> 139 MB. A correction the apply read afresh or found
  // standing reads as its receipt recorded; only one left unchecked is compared.
  "an apply over 100 standing corrections, a filing elsewhere moving the version" should "read none of their answers again" in {
    var asks        = 0
    val counted     = new services.identity.ForwardingIdentityLookups(lalkas) {
      private def ask[A](answer: => A): A = { asks += 1; answer }
      override def candidates(query: services.identity.vocabulary.CandidateQuery) = ask(lalkas.candidates(query))
      override def film(tmdbId: Int)                                             = ask(lalkas.film(tmdbId))
      override def releaseDay(tmdbId: Int)                                       = ask(lalkas.releaseDay(tmdbId))
      override def cast(tmdbId: Int)                                             = ask(lalkas.cast(tmdbId))
      override def overview(tmdbId: Int)                                         = ask(lalkas.overview(tmdbId))
    }
    val (s, groups) = correcting(changes = _ => Some(Set("filmweb|title|another film")), tmdb = counted)
    val first       = decide(s, groups)
    first.forall(_.basis == ResolverDecision.Basis.Corrected) shouldBe true
    asks = 0
    decide(s, groups, version = 2L) shouldBe first
    asks shouldBe 0   // no TMDB answer a standing correction read is read again: 4 while every apply compared them
  }

  "every scenario" should "name the key shapes it holds, each of one scenario at least" in {
    scenarios.map(_.name).toSet shouldBe Covers.keySet
    Covers.values.flatten.toSeq.distinct should not be empty
  }
}

object RoundAllocationBudgetsSpec {
  /** The clusters (or listings) each scenario applies. */
  val Clusters = 100

  /** The key shapes (every type extending `HeldAnswers.Key`, `SourcedKey` or `SnapshotKey` in `services.identity.agreement`)
   *  each scenario's budget holds, by the name `RoundKeyBudgetCoverageSpec` finds them under. A shape no scenario names fails
   *  that spec: give it a scenario here, with its [[tools.costs.PerformanceBudgets]] row, before it has a caller.
   *  The families' answers (`FamilyKey`) are held by the verdicts' resolves and by `PerformanceBudgets.AgreementProductionRounds`
   *  (DecisionRoundsSpec), whose rounds they are. */
  val Covers: Map[String, Seq[String]] = Map(
    "cluster verdicts" -> Seq("VerdictKey", "FamilyKey", "ResolveKey", "Found", "Attempted", "Tried"),
    "fill"             -> Seq("LookupKey"),
    "posters"          -> Seq("PosterKey"),
    "corrections"      -> Seq("CorrectionKey", "Candidates", "Verdict"),
    "catalogue"        -> Seq("CatalogueKey"),
    "inline asks"      -> Seq("VerdictKey", "CorrectionKey", "Asked"))
}
