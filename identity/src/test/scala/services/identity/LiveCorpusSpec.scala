package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import tools.IndependentCases

import scala.jdk.CollectionConverters.*
import services.identity.vocabulary.{AnswersChanged, CandidateQuery, PinConstraints, Question, TitleDecorations}
import services.identity.measures.Listing
import ratchets.testsupport.ThePoint.thePoint

/** The corpus context kept current event by event equals the one derived whole from the listings
 *  held, on every key, after every event of a random sequence. */
class LiveCorpusSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val Seeds      = 1L to 24L

  /** Every key the whole context holds, read through both. */
  private def differences(live: LiveCorpus, held: Iterable[Listing], lookups: FillingLookups): Seq[String] = {
    val whole = CandidateGeneration.gathered(held.toSeq.sorted.distinctBy(_.key), lookups, normalizer, PinConstraints(Nil), TitleDecorations.None)
    val reads = CorpusContext.Reads.of(whole.nodes, whole.recorded.values.map(_.film).toSeq, whole.recorded.keySet, whole.answers.keySet.toSet, normalizer.sanitize)
    val (a, b) = (live.slice(reads), whole.context.slice(reads))
    Seq(
      Option.when(a.candidates != b.candidates)(s"candidates ${(a.candidates.toSet diff b.candidates.toSet).take(2)} vs ${(b.candidates.toSet diff a.candidates.toSet).take(2)}"),
      Option.when(a.houses != b.houses)(s"houses ${a.houses} vs ${b.houses}"),
      Option.when(a.groups != b.groups)("title groups"),
      Option.when(a.reached != b.reached)(s"reached ${(a.reached.toSet diff b.reached.toSet).take(2)} vs ${(b.reached.toSet diff a.reached.toSet).take(2)}"),
      Option.when(a.wholeTitles != b.wholeTitles)("whole titles"),
      Option.when(a.answers != b.answers)(s"answers ${(a.answers.toSet diff b.answers.toSet).take(2)} vs ${(b.answers.toSet diff a.answers.toSet).take(2)}"),
      Option.when(a.digest != b.digest)("digest"),
      Option.when(live.nodeCount != whole.nodes.size)(s"node count ${live.nodeCount} vs ${whole.nodes.size}"),
      // the evidence a node's head listing reads, and none for the listings beside it
      Option.when(whole.nodes.exists(node => live.evidenceOf(node.first).map(_.measured) != Some(node.evidence.measured)))("head evidence"),
      Option.when(whole.nodes.exists(node => node.listings.filterNot(_.key == node.first.key).exists(live.evidenceOf(_).isDefined)))("evidence of a listing beside its head"),
      Option.when(live.houseRanking != whole.context.houseRanking)("house ranking"),
      // Of every film an answer ever named, the live context holds a candidate of exactly the ones the whole one records.
      Some(lookups.namedFilms.filter(live.candidate(_).isDefined)).filter(_ != whole.recorded.keySet)
        .map(holding => s"candidates held of ${(holding diff whole.recorded.keySet).take(2)}, not of ${(whole.recorded.keySet diff holding).take(2)}")
    ).flatten
  }

  private def divergence(seed: Long): Option[String] = {
    val corpus = GeneratedIdentityCorpus.standard(seed, normalizer)
    divergence(s"seed $seed", corpus.listings, corpus.lookups, seed)
  }

  private def divergence(label: String, listings: Seq[Listing], inner: IdentityLookups, seed: Long,
                         slices: LiveCorpus.Slices = LiveCorpus.Slices.Default,
                         observed: IdentityLookups => IdentityLookups = identity): Option[String] = {
    val lookups = FillingLookups.seeded(inner, seed)
    val read    = observed(lookups)
    val live    = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None, slices)
    val random  = new RandomIdentityEvents(listings, lookups, seed)
    random.events.zipWithIndex.flatMap { case (event, step) =>
      take(live, event, read)
      differences(live, random.held.values, lookups).headOption.map(d => s"$label, step $step (${event.label}): $d")
    }.nextOption()
  }

  private def take(live: LiveCorpus, event: IdentityEvent, read: IdentityLookups): Unit = event match {
    case IdentityEvent.Seen(listings) => live.seen(listings, read)
    case IdentityEvent.Gone(keys)     => live.gone(keys, read)
    case IdentityEvent.Answered(c)    => live.answered(c, read)
  }

  /** What the corpus holds beside its node evidence, after every event of `seed`'s sequence, and the films it holds a
   *  candidate of: its records, their candidates and its indexes. */
  private def heldBesideEvidence(seed: Long): (Class[?] => Long, LiveCorpus, FillingLookups, Set[Int]) = {
    val (corpus, lookups)  = GeneratedIdentityCorpus.filled(seed, normalizer)
    val live    = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None)
    val random  = new RandomIdentityEvents(corpus.listings, lookups, seed)
    random.events.foreach(take(live, _, lookups))
    val evidence = random.held.values.flatMap(live.evidenceOf).toSeq
    val evidenceRoots = Seq[AnyRef](normalizer, PinConstraints(Nil), TitleDecorations.None) ++ evidence
    // instances of a class the corpus holds beyond its evidence: a difference of two totals, never a layout's address-keyed `subtract`
    val layout = (kind: Class[?]) => Footprint.instancesBeside(Seq(live), evidenceRoots, kind)
    (layout, live, lookups, lookups.namedFilms.filter(live.candidate(_).isDefined).map(_.value))
  }

  "the live corpus context" should "equal the whole one on every key after every event" in {
    IndependentCases.flatMap(Seeds)(divergence) shouldBe empty
  }

  it should "equal it on the corpora whose families read each other's facts" in {
    val cases = for  corpus <- CrossFamilyCorpora.all(normalizer); seed <- Seeds  yield (corpus, seed)
    val divergences = IndependentCases.flatMap(cases) { case (corpus, seed) =>
      divergence(s"${corpus.label} / $seed", corpus.listings, corpus.lookups, seed) }
    divergences shouldBe empty
  }

  it should "equal it over listings whose titles sanitise to nothing, which no title group or whole title holds" in {
    val listings = Seq(FilmTable.listing(models.Helios, "???"), FilmTable.listing(models.Multikino, "!!!"), FilmTable.listing(models.Multikino, "Lalka"))
    IndependentCases.flatMap(Seeds)(seed => divergence(s"punctuation titles / $seed", listings, new FilmTable(Nil, normalizer), seed)) shouldBe empty
  }

  it should "equal it over translated listings, whose billed titles are venue titles of the film their original names" in {
    val billed = (venue: models.Cinema) => FilmTable.listing(venue, "Zwei Tage in Paris").copy(originalTitle = Some("Two Days in Paris"))
    val listings = Seq(billed(models.Helios), billed(models.Multikino), FilmTable.listing(models.Helios, "Two Days in Paris"))
    val films    = new FilmTable(Seq(FilmTable.F(77, "Two Days in Paris", 2007, "Julie Delpy", 96, 5.0)), normalizer)
    IndependentCases.flatMap(Seeds)(seed => divergence(s"translated listings / $seed", listings, films, seed)) shouldBe empty
  }

  it should "report a piece as moved exactly when listings arriving or leaving take it across the banner spread" in {
    val read     = FillingLookups.seeded(new FilmTable(Nil, normalizer), 1L)
    val live     = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None)
    val banner   = normalizer.sanitize("Młode Horyzonty")
    val festival = (1 to CorpusContext.BannerSpread + 1).map(n => FilmTable.listing(models.Helios, s"Młode Horyzonty - Film $n"))
    live.seen(festival.take(CorpusContext.BannerSpread - 1), read)
    val crossing = live.seen(Seq(festival(CorpusContext.BannerSpread - 1)), read).segments
    val beyond   = live.seen(festival.takeRight(1), read).segments
    val above    = live.gone(festival.takeRight(1).map(_.key), read).segments
    val leaving  = live.gone(Seq(festival(CorpusContext.BannerSpread - 1).key), read).segments
    crossing should contain(banner)
    beyond should not contain banner
    above should not contain banner
    thePoint { leaving should contain(banner) }
  }

  it should "read a film's record anew when it is re-recorded, and not before" in {
    val (before, after) = (FilmTable.F(77, "Two Days in Paris", 2007, "Julie Delpy", 96, 5.0), FilmTable.F(77, "Two Days in Paris", 2007, "Julie Delpy", 120, 5.0))
    val (old, revised)  = (new FilmTable(Seq(before), normalizer), new FilmTable(Seq(after), normalizer))
    val listings        = Seq(FilmTable.listing(models.Helios, "Two Days in Paris"))
    val runtime         = (live: LiveCorpus) => live.candidate(TmdbId(77)).flatMap(_.film.runtime)
    IndependentCases.flatMap(Seeds) { seed =>
      val rerecorded = new java.util.concurrent.atomic.AtomicBoolean(false)
      val inner      = new ForwardingIdentityLookups(old) { override def film(id: TmdbId) = if rerecorded.get then revised.film(id) else old.film(id) }
      val lookups = FillingLookups.seeded(inner, seed)
      val live    = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None)
      live.seen(listings, lookups)
      Iterator.continually(lookups.answer()).takeWhile(!_.isEmpty).foreach(live.answered(_, lookups))
      val first   = runtime(live)
      rerecorded.set(true)
      live.answered(AnswersChanged(Set.empty, Set(TmdbId(77))), lookups)
      Option.when((first, runtime(live)) != (Some(96), Some(120)))(s"seed $seed: $first, then ${runtime(live)}")
    } shouldBe empty
  }

  it should "call a piece a banner only from the banner spread of whole titles, and never a whole title itself" in {
    def context(titles: Seq[String]) = CandidateGeneration.gathered(titles.map(FilmTable.listing(models.Helios, _)).sorted.distinctBy(_.key),
      FillingLookups.seeded(new FilmTable(Nil, normalizer), 1L), normalizer, PinConstraints(Nil), TitleDecorations.None).context
    val banner   = normalizer.sanitize("Młode Horyzonty")
    val festival = (1 to CorpusContext.BannerSpread).map(n => s"Młode Horyzonty - Film $n")
    context(festival.init).bannerSegment(banner) shouldBe false
    context(festival).bannerSegment(banner) shouldBe true
    thePoint { context("Młode Horyzonty" +: festival).bannerSegment(banner) shouldBe false }
  }

  it should "file each record under the season productions its titles name, and none for a title with no season" in {
    import services.identity.measures.Film
    val (rbo, met, nutcracker, plain) = (Film("Royal Ballet & Opera 2026/27: Cosi fan tutte"), Film("Metropolitan Opera 2026/27: Cosi fan tutte"),
      Film("Royal Ballet & Opera 2026/27: The Nutcracker"), Film("Cosi fan tutte"))
    val byPair = CorpusContext.seasonProductions(Seq(TmdbId(1) -> rbo, TmdbId(2) -> met, TmdbId(3) -> nutcracker, TmdbId(4) -> plain))
    val works  = (film: Film) => services.identity.measures.StageRelays.seasonWorks(film)
    works(plain) shouldBe empty
    byPair.values.map(_.map(_.value)).toSet should contain(Set(1, 2))                      // one work, two houses' productions of the season
    byPair.keySet shouldBe (works(rbo) ++ works(met) ++ works(nutcracker))
    thePoint {
      byPair.map { case (pair, ids) => pair -> ids.map(_.value) }.toMap shouldBe
        Seq(1 -> rbo, 2 -> met, 3 -> nutcracker).flatMap { case (id, film) => works(film).map(_ -> id) }.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap
    }
  }

  it should "prefetch in bounded slices, and equal the whole one however small they are" in {
    val prefetched = new java.util.concurrent.ConcurrentLinkedQueue[(Int, Int, Int)]()
    val slices     = LiveCorpus.Slices(nodes = 2, details = 3, records = 4)
    def counting(inner: IdentityLookups): IdentityLookups = new IdentityLookups {
      def hasDetail(listing: Listing)          = inner.hasDetail(listing)
      def detail(listing: Listing)             = inner.detail(listing)
      def candidates(query: CandidateQuery)    = inner.candidates(query)
      def film(tmdbId: TmdbId)                    = inner.film(tmdbId)
      override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit =
        { prefetched.add((queries.size, films.size, details.size)); () }
    }
    IndependentCases.flatMap(Seeds) { seed =>
      val corpus = GeneratedIdentityCorpus.standard(seed, normalizer)
      divergence(s"seed $seed", corpus.listings, corpus.lookups, seed, slices, counting)
    } shouldBe empty
    thePoint {
      prefetched.asScala.map(_._2).max should (be > 0 and be <= slices.records)
      prefetched.asScala.map(_._3).max should (be > 0 and be <= slices.details)
    }
  }

  it should "hold its records LEAN: no reader leaves title forms on one, and a film with no venue titles has one candidate" in {
    val titleForm = classOf[services.identity.measures.TitleTextMeasures.TitleForm]
    val candidate = classOf[services.identity.measures.Candidate]
    val fatRecords = IndependentCases.flatMap(1L to 6L) { seed =>
      val (layout, live, lookups, films) = heldBesideEvidence(seed)
      val retitled = films.count(id => live.candidate(TmdbId(id)).map(_.film.alternativeTitles) !=
        lookups.film(TmdbId(id)).answered.flatten.map(_.alternativeTitles).orElse(live.candidate(TmdbId(id)).map(_ => Nil)))
      Seq(
        Option.when(layout(titleForm) > 0)(s"seed $seed: ${layout(titleForm)} title forms held on records"),
        Option.when(layout(candidate) > films.size + retitled)(
          s"seed $seed: ${layout(candidate)} candidates held of ${films.size} films, $retitled retitled")
      ).flatten
    }
    fatRecords shouldBe empty
  }

  /** `inner` as a store's lookups read it: each hit and each record decoded afresh from the film's one stored record
   *  document ([[IdentityAnswerBson]]), as `StoredTmdbLookups` decodes them -- equal values, never one instance. */
  private final class StoredRecords(inner: IdentityLookups) extends ForwardingIdentityLookups(inner) {
    // as the driver reads it: raw bytes, each string decoded afresh, never the instances the record was written from
    private def stored(id: Int) = inner.film(TmdbId(id)).answered.flatten.map(film =>
      new org.bson.RawBsonDocument(IdentityAnswerBson.record(film), new org.bson.codecs.BsonDocumentCodec()))
    override def candidates(query: CandidateQuery) = inner.candidates(query).map(_.map(hit =>
      stored(hit.tmdbId.value).fold(hit)(IdentityAnswerBson.hitOf(hit.tmdbId, _, hit.popularity))))
    override def film(id: TmdbId)            = inner.film(id).map(_.flatMap(_ => stored(id.value).map(IdentityAnswerBson.recordOf)))
  }

  private def heldField[A](live: LiveCorpus, name: String): A = {
    val field = classOf[LiveCorpus].getDeclaredFields.find(_.getName.endsWith(name)).getOrElse(fail(s"LiveCorpus holds no $name"))
    field.setAccessible(true)
    field.get(live).asInstanceOf[A]
  }

  it should "hold each node's reached films UNBOXED by title key: no Integer an id" in {
    val boxedIds = IndependentCases.flatMap(1L to 6L) { seed =>
      val (_, live, _, _) = heldBesideEvidence(seed)
      // a TMDB id is above the JVM's small-integer cache: a Set[Int] of them held one Integer an id
      val held = Footprint.of(heldField[AnyRef](live, "reachedByKey"))
      Option.when(held.getClassCounts.count(classOf[java.lang.Integer]) > 0)(
        s"seed $seed: ${held.getClassCounts.count(classOf[java.lang.Integer])} Integers in ${held.totalSize} B of reached sets")
    }
    boxedIds shouldBe empty
  }

  it should "hold a recorded film's best HITS on its record's own title and year, no copy beside it" in {
    import services.identity.measures.Film
    import services.identity.vocabulary.{Answer, Hit}
    val sharedCopies = IndependentCases.flatMap(1L to 6L) { seed =>
      val corpus = GeneratedIdentityCorpus.standard(seed, normalizer)
      val live   = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None)
      live.seen(corpus.listings, new StoredRecords(corpus.lookups))
      val records = heldField[LiveCorpus.FilmMap[Answer[Option[Film]]]](live, "records")
      val hits    = heldField[LiveCorpus.FilmMap[Map[CandidateQuery, Hit]]](live, "bestHits")
      val recorded = hits.collect { case (id, byQuery) if records.get(id).exists(_.answered.flatten.isDefined) => byQuery.values }.flatten.toSeq
      val films    = records.values.flatMap(_.answered.flatten).toSeq
      val beside   = (kind: Class[?]) => Footprint.instancesBeside(recorded, films, kind)
      Seq(classOf[String], classOf[Some[?]]).flatMap(kind => Option.when(beside(kind) > 0)(
        s"seed $seed: ${beside(kind)} ${kind.getSimpleName}s held by ${recorded.size} hits beside their records"))
    }
    sharedCopies shouldBe empty
  }

  it should "hold open exactly the questions it holds unanswered: its gaps, and no question of another kind" in {
    val (_, live, _, _) = heldBesideEvidence(3L)
    val gaps = live.gaps
    (gaps.queries.size + gaps.films.size) should be > 0
    gaps.queries.map(query => live.holdsOpen(Question.Candidate(query))) should (not be empty and contain only true)
    gaps.films.map(id => live.holdsOpen(Question.FilmRecord(id))) should (not be empty and contain only true)
    live.holdsOpen(Question.Candidate(CandidateQuery.Title("a title no node asked"))) shouldBe false
    live.holdsOpen(Question.Person(models.TmdbPersonId(1))) shouldBe false
  }

  "a corpus film map" should "hold a film's value by its id, whichever way it was added, and give them back" in {
    val films = LiveCorpus.FilmMap.empty[String]
    films += (TmdbId(5) -> "five")
    films.update(TmdbId(7), "seven")
    (films.contains(TmdbId(5)), films.contains(TmdbId(6)), films.get(TmdbId(7)), films.knownSize) shouldBe (true, false, Some("seven"), 2)
    films.toMap shouldBe Map(TmdbId(5) -> "five", TmdbId(7) -> "seven")
    films -= TmdbId(5)
    films.keySet shouldBe Set(TmdbId(7))
  }
}
