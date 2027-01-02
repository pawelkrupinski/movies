package services.identity

import tools.costs.MeasuresPerformance
import models.TmdbId
import services.identity.measures.{Candidate, CreditRelation, Film, IdentityMeasures, Measure, MeasuredListing, Scored}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.measures.IdentityMeasures.{ListingFilm, ListingListing}
import ratchets.testsupport.ThePoint.thePoint

/**
 * The resolver's hottest helpers answer without allocating per call what they used to: on worker-pl the identity model's
 * thread allocated 727 of the worker's 1,084 MB/min (JFR 2026-10-05), most of it boxes, options, tuples and iterators
 * built per measure and thrown away — enough, in a 125 MB eden, to drag its working set into the old generation. Beside each
 * budget an untagged case holds the answer to what the allocating form gave.
 */
class ResolverAllocationSpec extends AnyFlatSpec with Matchers {
  private val model = IdentityCalibration.resolver

  /** `body` allocates fewer than `budget` bytes per call on this thread — its answer read as a primitive, never boxed:
   *  the median of five batches of calls, after one unmeasured batch that loads and links what it reads lazily.
   *
   *  Measured ONLY in a JVM without escape analysis ([[ResolverAllocationIntegrationSpec]] runs this suite in one): with it
   *  on, what a call allocates depends on what C2 managed to scalar-replace, which depends on the JIT's state, not the
   *  code — the dated-title check measured 28.3–28.9k bytes a call alone, 32.6k inside the parallel `common/test`
   *  (other suites' calls had left the shared title code megamorphic), and 33.4k with escape analysis off. In production,
   *  behind the resolver's deep megamorphic paths, none of it is scalar-replaced (the allocations stood in its JFR), so
   *  the escape-free count is both the deterministic one and production's. In the shared test JVM this only runs `body`. */
  private def allocatesUnder(budget: Double)(body: java.util.function.DoubleSupplier): Unit = {
    val Batch = 2000
    var sink  = 0.0
    def batch(): Double = {
      val (_, bytes) = tools.ThreadAllocation.of { var j = 0; while j < Batch do { sink += body.getAsDouble; j += 1 } }
      bytes.toDouble / Batch
    }
    if !ResolverAllocationSpec.escapeAnalysisOff then sink += body.getAsDouble
    else {
      batch()
      val perCall = Seq.fill(5)(batch()).sorted.apply(2)
      perCall should be < budget
    }
    if sink.isNaN then fail("unreachable")
  }

  private val listing = MeasuredListing("Samson i Dalila", year = Some(2026), directors = Seq("Darko Tresnjak"), runtime = Some(180))
  private val film    = Film("Samson et Dalila", year = Some(2026), directors = Some(Seq("Darko Tresnjak")), runtime = Some(178))
  private val measures = IdentityMeasures.listingFilm(listing, film, searchRank = Some(1), rivals = 2, corroboratingVenues = 3)
  private val pairMeasures = IdentityMeasures.listingListing(listing, listing.copy(title = "Samson i Dalila (MET Opera)"), IdentityMeasures.Venues.Different,
    sharedChainId = IdentityMeasures.SharedChainId.Unshared)

  private val scoredScopes = Seq(ListingFilm -> measures, ListingListing -> pairMeasures)

  "a calibrated score" should "be the prior plus each signal's contribution" in {
    scoredScopes.foreach { case (scope, m) =>
      model.logOdds(scope, m) shouldBe (model.scopes(scope).prior + model.contributions(scope, m).map(_._2).sum)
      model.contributionSum(scope, m) shouldBe model.contributions(scope, m).map(_._2).sum
    }
  }

  it should "be summed without a box, option or tuple per signal" taggedAs MeasuresPerformance in {
    scoredScopes.foreach { case (scope, m) =>
      withClue(s"$scope: ")(allocatesUnder(8.0)(() => model.logOdds(scope, m)))
      withClue(s"$scope: ")(allocatesUnder(8.0)(() => model.contributionSum(scope, m)))
    }
  }

  private val cannot   = scala.collection.mutable.HashMap(1 -> scala.collection.mutable.Set(2, 3), 2 -> scala.collection.mutable.Set(1))
  private val filmOfId = scala.collection.mutable.HashMap(4 -> TmdbId(10), 5 -> TmdbId(11), 6 -> TmdbId(10))

  "the constraint solver's join check" should "forbid a cannot-link or two different films, and nothing else" in {
    ConstraintSolver.forbids(cannot, filmOfId, 1, 2) shouldBe true
    ConstraintSolver.forbids(cannot, filmOfId, 1, 4) shouldBe false
    ConstraintSolver.forbids(cannot, filmOfId, 4, 5) shouldBe true
    ConstraintSolver.forbids(cannot, filmOfId, 4, 6) shouldBe false
    ConstraintSolver.forbids(cannot, filmOfId, 7, 8) shouldBe false
  }

  it should "ask its cannot-links without an option per call" taggedAs MeasuresPerformance in {
    allocatesUnder(8.0)(() => if ConstraintSolver.forbids(cannot, filmOfId, 1, 4) then 1.0 else 0.0)
  }

  "a title token run" should "be judged as startsWith and endsWith judge it" in {
    import services.titles.TitleContainment.{isTokenRun, tokens}
    val cases = Seq("Diuna" -> "Diuna część druga", "Diuna" -> "Kino na leżakach: Diuna", "Diuna" -> "Diuna", "Obcy" -> "Ósmy pasażer Nostromo",
      "Dzień" -> "Najdłuższy dzień w roku", "Lalka" -> "Lalka 2D PL", "Lalka 2D" -> "Lalka 2D PL", "" -> "Lalka")
    for ((a, b) <- cases; (x, y) <- Seq(tokens(a) -> tokens(b), tokens(b) -> tokens(a), tokens(a).toVector -> tokens(b).toVector,
                                       tokens(a).toVector -> tokens(b))) {
      withClue(s"$x / $y: ")(isTokenRun(x, y) shouldBe (x.nonEmpty && y.lengthIs > x.length && (y.startsWith(x) || y.endsWith(x))))
    }
  }

  it should "be judged without an iterator per call" taggedAs MeasuresPerformance in {
    import services.titles.TitleContainment.{isTokenRun, tokens}
    val (base, whole) = (tokens("Diuna"), tokens("Kino na leżakach: Diuna"))
    thePoint {
      allocatesUnder(8.0)(() => if isTokenRun(base, whole) then 1.0 else 0.0)
    }
  }

  "a candidate's own evidence" should "be the sums of the contributions it keeps" in {
    val weights = new EvidenceWeights(model)
    val own     = model.contributions(ListingFilm, measures).collect { case (name, weight) if !weights.Priors(name) => weight }.sum
    weights.ownContributions(measures) shouldBe own
    val veto    = model.contributions(ListingFilm, measures).collect { case (name, weight) if !weights.Priors(name) && weight >= 0 => weight }.sum
    model.contributionSumWhere(ListingFilm, measures, (name, weight) => !weights.Priors(name) && weight >= 0) shouldBe veto
    model.contributionSumWhere(ListingFilm, measures, (name, _) => name == "nothing") shouldBe 0.0
    val lent    = model.contributions(ListingFilm, measures).map { case (name, w) => if weights.Priors(name) then math.max(0.0, w) else w }.sum
    thePoint {
      model.contributionSumWhere(ListingFilm, measures, (_, _) => true, (name, w) => if weights.Priors(name) then math.max(0.0, w) else w) shouldBe lent
    }
  }

  it should "be summed without a tuple or box per signal" taggedAs MeasuresPerformance in {
    val weights = new EvidenceWeights(model)
    thePoint {
      allocatesUnder(32.0)(() => weights.ownContributions(measures))
      allocatesUnder(96.0)(() => weights.factsProbability(measures))
    }
  }

  private val filmIds = (1L to 500L).map(id => id -> (1 to 40).map(i => models.ListingKey.Native(s"Venue $i", s"https://v/$id/$i", s"Film $id"): models.ListingKey).toSet)

  "each listing's film id" should "be the ids its films hold, and none for a listing of no film" in {
    val reference = filmIds.flatMap { case (id, ls) => ls.map(_ -> id) }.toMap
    val built     = IdAssigner.Assignment(filmIds, 501L).idOfListing
    built shouldBe reference
    reference shouldBe built
    built.get(models.ListingKey.Native("nowhere", "x", "y")) shouldBe None
    built.count { case (l, id) => reference.get(l).exists(_ != id) } shouldBe 0
  }

  it should "be one hash table built to size, with nothing copied as it grows" taggedAs MeasuresPerformance in {
    val (_, bytes) = tools.ThreadAllocation.of(IdAssigner.Assignment(filmIds, 501L).idOfListing.size)
    thePoint {
      withClue(s"$bytes bytes for 20,000 listings: ")(bytes should be < 1600000L)
    }
  }

  "an accent fold of a title already ASCII" should "be the title itself, and any other title folded" in {
    import tools.TextNormalization.deburr
    deburr("The Brutalist") should be theSameInstanceAs "The Brutalist"
    deburr("Łódź Żółć") shouldBe "lodz Zolc"
    deburr("Amélie") shouldBe "Amelie"
    deburr("") shouldBe ""
    deburr("\u007f") shouldBe "\u007f"
    deburr("\u0080x") shouldBe "\u0080x"
  }

  it should "be asked without a stream per call" taggedAs MeasuresPerformance in {
    val ascii = "Kino na leżakach".filter(_ < 0x80)
    thePoint {
      allocatesUnder(8.0)(() => tools.TextNormalization.deburr(ascii).length.toDouble)
    }
  }

  private val manyTitled = film.copy(alternativeTitles = (1 to 30).map(i => s"Samson und Dalila Fassung $i") :+ "Samson i Dalila")
  private val asked      = listing.copy(searchTitles = Seq("Samson i Dalila", "Samson et Dalila", "Opera"))

  "a listing's search groups against a film" should "be the search titles the film is titled by, each once" in {
    def reference(l: MeasuredListing, f: Film) = {
      val titles = (f.title +: (f.originalTitle.toSeq ++ f.alternativeTitles)).map(IdentityMeasures.key).toSet
      l.searchTitles.map(IdentityMeasures.key).filter(titles).distinct
    }
    Seq(asked -> manyTitled, asked -> film, listing -> manyTitled).foreach { case (l, f) => IdentityMeasures.searchGroups(l, f) shouldBe reference(l, f) }
  }

  it should "key each title once, not per pair" taggedAs MeasuresPerformance in {
    allocatesUnder(512.0)(() => IdentityMeasures.searchGroups(asked, manyTitled).size.toDouble)   // was 11,344
  }

  "a listing's measures against a film" should "be the map they were, held in slots" in {
    import scala.collection.immutable.HashMap
    val pairs = Seq(listing -> film, listing.copy(year = None, directors = Nil) -> film.copy(directors = None, popularity = Some(12.0)),
      MeasuredListing("Diuna: Część druga", year = Some(2024)) -> Film("Dune: Part Two", originalTitle = Some("Dune: Part Two"), year = Some(2024)),
      MeasuredListing("Gone With The Wind (2026)") -> Film("Gone with the Wind", year = Some(1939), directors = Some(Seq("Victor Fleming"))))
    pairs.foreach { case (l, f) =>
      val m   = IdentityMeasures.listingFilm(l, f, searchRank = Some(2), rivals = 1, corroboratingVenues = 4)
      val ref = HashMap.from(m.iterator)
      m shouldBe ref
      ref shouldBe m
      m.hashCode shouldBe ref.hashCode
      m.keySet shouldBe ref.keySet
      ref.keysIterator.foreach(k => (m.get(k), m.getOrElse(k, null), m(k), m.contains(k)) shouldBe ((ref.get(k), ref(k), ref(k), true)))
      m.get("nothing") shouldBe None
      m.getOrElse("nothing", null) shouldBe null
      (m + ("director" -> Measure.Category("same_person"))) shouldBe (ref + ("director" -> Measure.Category("same_person")))
      (m + ("other" -> Measure.Category("x"))) shouldBe (ref + ("other" -> Measure.Category("x")))
      (m ++ IdentityMeasures.PublishedYear.map(_ -> IdentityMeasures.MissingListing)) shouldBe (ref ++ IdentityMeasures.PublishedYear.map(_ -> IdentityMeasures.MissingListing))
      m.removed("rivals") shouldBe ref.removed("rivals")
      m.filterNot(_._1 == "year.delta") shouldBe ref.filterNot(_._1 == "year.delta")
      IdentityMeasures.comparedFacts(ListingFilm, m) shouldBe IdentityMeasures.comparedFacts(ListingFilm, ref)
      model.probability(ListingFilm, m) shouldBe model.probability(ListingFilm, ref)
    }
  }

  it should "be built without a hash map and tuples per pair" taggedAs MeasuresPerformance in {
    val title = IdentityMeasures.titleRelation(listing, film)
    thePoint {
      allocatesUnder(2000.0)(() => IdentityMeasures.listingFilmTitled(listing, film, Some(1), 2, 3, title).size.toDouble)   // was 3,600: the hash map, its nodes and an entry tuple each
    }
  }

  private val met   = MeasuredListing("The Metropolitan Opera: Così fan tutte", year = Some(2026), directors = Seq("The Metropolitan Opera", "Phelim McDermott"))
  private val opera = Film("The Metropolitan Opera: Così fan tutte", year = Some(2026), directors = Some(Seq("Phelim McDermott")))

  "a film's director credited by its house's name" should "be matched past the house, and missing where the house is all" in {
    val alone = met.copy(directors = Seq("The Metropolitan Opera"))
    IdentityMeasures.listingFilm(met, opera, Some(1), 0, 0)("director") shouldBe Measure.Category("same_person")
    IdentityMeasures.listingFilm(alone, opera, Some(1), 0, 0)("director") shouldBe IdentityMeasures.MissingListing
  }

  it should "be read from tokens worked out once per listing and film" taggedAs MeasuresPerformance in {
    val title = IdentityMeasures.titleRelation(met, opera)
    thePoint {
      allocatesUnder(6500.0)(() => IdentityMeasures.listingFilmTitled(met, opera, Some(1), 0, 0, title).size.toDouble)   // was 8,469: every name and title tokenised per pair
    }
  }

  "a credit weighed against one in another script" should "be read in Latin letters, matching its transliterated name" in {
    val bi    = Film("Kaili Blues", year = Some(2015), directors = Some(Seq("毕赣")))
    val names = Seq("Bi Gan", "Mikhail Ivanov", "Pedro Almodóvar", "Ivanov, Petrov", "Иван Петров", "")
    names.foreach { name =>
      val credits = new CreditRelation.Credits(Seq(name))
      credits.inLatin.names shouldBe credits.names.map(n => com.ibm.icu.text.Transliterator.getInstance("Any-Latin; Latin-ASCII").transliterate(n))
    }
    IdentityMeasures.listingFilm(MeasuredListing("Kaili Blues", directors = Seq("Bi Gan")), bi, Some(1), 0, 0)("director") shouldBe
      Measure.Category("same_person")
  }

  "a credit already in Latin letters" should "be read as it is, not transliterated" taggedAs MeasuresPerformance in {
    allocatesUnder(512.0)(() => new CreditRelation.Credits(Seq("Mikhail Ivanov")).inLatin.names.size.toDouble)
  }

  "a name read in Latin letters" should "be what ICU's transliteration gives, ASCII or not" in {
    val icu   = com.ibm.icu.text.Transliterator.getInstance("Any-Latin; Latin-ASCII")
    val ascii = (0 until 0x80).map(_.toChar.toString) ++ Seq("Maryna Er Gorbach", "O'Brien, D.J.", "Jean-Luc Godard", "  tabs\tand\nlines ")
    ascii.foreach(name => withClue(name.map(_.toInt))(CreditRelation.latinized(name) shouldBe icu.transliterate(name)))
    Seq("Pedro Almodóvar", "Иван Петров", "毕赣").foreach(name => CreditRelation.latinized(name) shouldBe icu.transliterate(name))
  }

  "an ASCII name read in Latin letters" should "be read without ICU's transliteration" taggedAs MeasuresPerformance in {
    // the agreement's first apply of 100 clusters spent 297 of 5268 sampled MB transliterating ASCII directors (JFR 2026-12-03)
    allocatesUnder(64.0)(() => CreditRelation.latinized("Maryna Er Gorbach").length.toDouble)
  }

  private val tosca = MeasuredListing("Royal Ballet and Opera: Tosca", runtime = Some(195))

  "a listing's billed stage works" should "name the work a banner bills" in {
    tosca.billedStageWorks should not be empty
  }

  it should "be read once per listing, every caller after the first given the same set" taggedAs MeasuresPerformance in {
    // read by its searches (once a year it is searched in), its evidence's key and each candidate's season rules
    allocatesUnder(64.0)(() => tosca.billedStageWorks.size.toDouble)
  }

  "two titles one typo apart" should "be told as their differing words are, and never for a number or two typos" in {
    import services.titles.TitleContainment.tokens
    def reference(a: Seq[String], b: Seq[String]): Boolean = a.size >= 2 && a.size == b.size && a != b && {
      val differing = a.indices.filter(i => a(i) != b(i))
      differing.sizeIs == 1 && IdentityMeasures.oneTypoApart(Seq("x", a(differing.head)), Seq("x", b(differing.head)))
    }
    val titles = Seq("Mission Impossible", "Mision Impossible", "Mission Impossibile", "Scary Movie 3", "Scary Movie 4", "Hunt Club", "Hurt Club",
      "Lalka", "Lalkar", "Mission Impossible II", "Mission Impossible III", "Kaili Blues", "Kaila Blues", "Another Round", "Anothre Rounds")
    for a <- titles; b <- titles do withClue(s"$a / $b: ")(IdentityMeasures.oneTypoApart(tokens(a), tokens(b)) shouldBe reference(tokens(a), tokens(b)))
    IdentityMeasures.oneTypoApart(tokens("Kaili Blues"), tokens("Kaila Blues")) shouldBe true
    IdentityMeasures.oneTypoApart(tokens("Scary Movie 3"), tokens("Scary Movie 4")) shouldBe false
    IdentityMeasures.oneTypoApart(tokens("Another Round"), tokens("Anothre Rounds")) shouldBe false
  }

  it should "be told without a vector of their differing words per pair" taggedAs MeasuresPerformance in {
    import services.titles.TitleContainment.tokens
    val (a, b) = (tokens("The Lord of the Rings Return of the King"), tokens("The Lord of the Rings Return of the Kings"))
    thePoint {
      allocatesUnder(64.0)(() => if IdentityMeasures.oneTypoApart(a, b) then 1.0 else 0.0)
    }
  }

  // Every projection reads the model's listings (~100k on worker-us) for the keys it holds and to adopt its objects; as a
  // list, a 24-byte cell each per projection, ~2.4 MB held for the projection's length and promoted (heap dump
  // 2026-10-05: IdentityProjection.Resolved.modelled was a top holder of dead list cells in the old generation).
  "the model's listings" should "be handed over as an array, the same listings" in {
    val corpus  = GeneratedIdentityCorpus.standard(3L, services.movies.SingleCountryNormalizer.titleNormalizer)
    val model   = new IncrementalResolver(corpus.lookups, services.movies.SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore)
    model.batch(seen = corpus.listings)
    val listings = model.listings
    listings shouldBe a[scala.collection.immutable.ArraySeq[?]]
    listings.map(_.key).toSet shouldBe corpus.listings.map(_.key).toSet
  }

  private val lynch = MeasuredListing("Mulholland Drive", year = Some(2001), directors = Seq("David Lynch"), runtime = Some(147))

  /** The film [[lynch]] takes, and rivals to it (the last one itself). */
  private def lynchRivals: (Scored, Seq[Scored]) = {
    def scored(film: Film) = { val m = IdentityMeasures.listingFilm(lynch, film, Some(1), 1, 0)
      PlainScored(Candidate(TmdbId(film.hashCode), film), model.probability(ListingFilm, m), m, denial = None, lynch, Some(1)) }
    val top    = scored(Film("Mulholland Drive", year = Some(2001), directors = None, runtime = None))
    top -> Seq(scored(Film("Mulholland Drive", year = Some(2001), directors = Some(Seq("David Lynch")), runtime = Some(146))),
      scored(Film("Mulholland Dr.", year = Some(1999), directors = Some(Seq("Someone Else")))), top)
  }

  "a rival fitting a listing's facts better" should "be the one whose answered facts weigh more" in {
    val weights       = new EvidenceWeights(model)
    val (top, rivals) = lynchRivals
    def reference(rival: Scored): Boolean =
      if rival.titleNamesIt then weights.own(rival) > weights.own(top)
      else {
        val unanswered = top.measures.collect { case (name, IdentityMeasures.MissingFilm) => name }.toSet
        def answered(s: Scored) = weights.ownContributions(s.measures.filterNot { case (name, _) => unanswered(name) })
        answered(rival) > answered(top)
      }
    rivals.foreach(r => weights.fitsBetter(r, top) shouldBe reference(r))
  }

  it should "be judged by sums in place" taggedAs MeasuresPerformance in {
    val weights       = new EvidenceWeights(model)
    val (top, rivals) = lynchRivals
    val rival         = rivals(1)
    thePoint {
      allocatesUnder(1000.0)(() => if weights.fitsBetter(rival, top) then 1.0 else 0.0)   // was 10,412
    }
  }

  /** A listing dating its title, and its candidates best first. */
  private def datedTitle: (Acceptance, Seq[Scored]) = {
    val dated  = MeasuredListing("Akademia Kina Polskiego: Drogówka (2012)")
    val films  = Seq(167179 -> Film("Drogówka", year = Some(2013)), 900001 -> Film("Drogówka", year = Some(1978)))
    val ranked = films.zipWithIndex.map { case ((id, film), i) =>
      val m = IdentityMeasures.listingFilm(dated, film, Some(i + 1), 1, 0)
      PlainScored(Candidate(TmdbId(id), film), model.probability(ListingFilm, m), m, denial = None, dated, Some(i + 1))
    }.sortBy(s => (-s.probability, s.candidate.tmdbId))
    new Acceptance(model) -> ranked
  }

  "a title dated by the year its film is from" should "take the film of that year" in {
    val (acceptance, ranked) = datedTitle
    Acceptance.ruleTaking(acceptance.aloneNamed(ranked), TmdbId(167179)) shouldBe Some("dated-title")
  }

  it should "be read off titles tokenised once per listing and film" taggedAs MeasuresPerformance in {
    val (acceptance, ranked) = datedTitle
    allocatesUnder(35000.0)(() => Acceptance.ruleTaking(acceptance.aloneNamed(ranked), TmdbId(167179)).size.toDouble)   // 33,392; was 41,882: both films' and the listing's titles tokenised per call
  }
}

object ResolverAllocationSpec {
  /** Whether this JVM runs without escape analysis, where [[ResolverAllocationSpec]]'s budgets are measured. */
  val escapeAnalysisOff: Boolean =
    java.lang.management.ManagementFactory.getPlatformMXBean(classOf[com.sun.management.HotSpotDiagnosticMXBean])
      .getVMOption("DoEscapeAnalysis").getValue == "false"

  /** Runs [[ResolverAllocationSpec]] in this JVM, exiting 1 unless it passes. */
  def main(args: Array[String]): Unit =
    if !org.scalatest.tools.Runner.run(Array("-oW", "-s", classOf[ResolverAllocationSpec].getName)) then System.exit(1)
}
