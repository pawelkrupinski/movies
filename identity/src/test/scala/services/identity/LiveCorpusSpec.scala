package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import tools.IndependentCases

import scala.jdk.CollectionConverters.*
import services.identity.vocabulary.{CandidateQuery, PinConstraints, TitleDecorations}
import services.identity.measures.Listing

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
      Option.when(live.houseRanking != whole.context.houseRanking)("house ranking"),
      // Of every film an answer ever named, the live context holds a candidate of exactly the ones the whole one records.
      Some(lookups.namedFilms.filter(live.candidate(_).isDefined)).filter(_ != whole.recorded.keySet)
        .map(holding => s"candidates held of ${(holding diff whole.recorded.keySet).take(2)}, not of ${(whole.recorded.keySet diff holding).take(2)}")
    ).flatten
  }

  private def divergence(seed: Long): Option[String] = {
    val corpus = GeneratedIdentityCorpus.generate(seed, normalizer, films = 12, listings = 48)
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
  private def heldBesideEvidence(seed: Long): (org.openjdk.jol.info.GraphLayout, LiveCorpus, FillingLookups, Set[Int]) = {
    val corpus  = GeneratedIdentityCorpus.generate(seed, normalizer, films = 12, listings = 48)
    val lookups = FillingLookups.seeded(corpus.lookups, seed)
    val live    = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None)
    val random  = new RandomIdentityEvents(corpus.listings, lookups, seed)
    random.events.foreach(take(live, _, lookups))
    val evidence = random.held.values.flatMap(live.evidenceOf).toSeq
    val layout   = Footprint.of(live).subtract(Footprint.of((Seq[AnyRef](normalizer, PinConstraints(Nil), TitleDecorations.None) ++ evidence)*))
    (layout, live, lookups, lookups.namedFilms.filter(live.candidate(_).isDefined).map(_.value))
  }

  "the live corpus context" should "equal the whole one on every key after every event" in {
    IndependentCases.flatMap(Seeds)(divergence) shouldBe empty
  }

  it should "equal it on the corpora whose families read each other's facts" in {
    val cases = for { corpus <- CrossFamilyCorpora.all(normalizer); seed <- Seeds } yield (corpus, seed)
    IndependentCases.flatMap(cases) { case (corpus, seed) =>
      divergence(s"${corpus.label} / $seed", corpus.listings, corpus.lookups, seed) } shouldBe empty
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
      val corpus = GeneratedIdentityCorpus.generate(seed, normalizer, films = 12, listings = 48)
      divergence(s"seed $seed", corpus.listings, corpus.lookups, seed, slices, counting)
    } shouldBe empty
    prefetched.asScala.map(_._2).max should (be > 0 and be <= slices.records)
    prefetched.asScala.map(_._3).max should (be > 0 and be <= slices.details)
  }

  it should "hold its records LEAN: no reader leaves title forms on one, and a film with no venue titles has one candidate" in {
    val titleForm = classOf[services.identity.measures.TitleTextMeasures.TitleForm]
    val candidate = classOf[services.identity.measures.Candidate]
    IndependentCases.flatMap(1L to 6L) { seed =>
      val (layout, live, lookups, films) = heldBesideEvidence(seed)
      val retitled = films.count(id => live.candidate(TmdbId(id)).map(_.film.alternativeTitles) !=
        lookups.film(TmdbId(id)).answered.flatten.map(_.alternativeTitles).orElse(live.candidate(TmdbId(id)).map(_ => Nil)))
      Seq(
        Option.when(layout.getClassCounts.count(titleForm) > 0)(s"seed $seed: ${layout.getClassCounts.count(titleForm)} title forms held on records"),
        Option.when(layout.getClassCounts.count(candidate) > films.size + retitled)(
          s"seed $seed: ${layout.getClassCounts.count(candidate)} candidates held of ${films.size} films, $retitled retitled")
      ).flatten
    } shouldBe empty
  }

  /** `inner` as a store's lookups read it: each hit and each record decoded afresh from the film's one stored record
   *  document ([[IdentityAnswerBson]]), as `StoredTmdbLookups` decodes them -- equal values, never one instance. */
  private final class StoredRecords(inner: IdentityLookups) extends IdentityLookups {
    // as the driver reads it: raw bytes, each string decoded afresh, never the instances the record was written from
    private def stored(id: Int) = inner.film(TmdbId(id)).answered.flatten.map(film =>
      new org.bson.RawBsonDocument(IdentityAnswerBson.record(film), new org.bson.codecs.BsonDocumentCodec()))
    def hasDetail(listing: Listing)       = inner.hasDetail(listing)
    def detail(listing: Listing)          = inner.detail(listing)
    def candidates(query: CandidateQuery) = inner.candidates(query).map(_.map(hit =>
      stored(hit.tmdbId.value).fold(hit)(IdentityAnswerBson.hitOf(hit.tmdbId, _, hit.popularity))))
    def film(id: TmdbId)                     = inner.film(id).map(_.flatMap(_ => stored(id.value).map(IdentityAnswerBson.recordOf)))
  }

  private def heldField[A](live: LiveCorpus, name: String): A = {
    val field = classOf[LiveCorpus].getDeclaredFields.find(_.getName.endsWith(name)).getOrElse(fail(s"LiveCorpus holds no $name"))
    field.setAccessible(true)
    field.get(live).asInstanceOf[A]
  }

  it should "hold each node's reached films UNBOXED by title key: no Integer an id" in {
    IndependentCases.flatMap(1L to 6L) { seed =>
      val (_, live, _, _) = heldBesideEvidence(seed)
      // a TMDB id is above the JVM's small-integer cache: a Set[Int] of them held one Integer an id
      val held = Footprint.of(heldField[AnyRef](live, "reachedByKey"))
      Option.when(held.getClassCounts.count(classOf[java.lang.Integer]) > 0)(
        s"seed $seed: ${held.getClassCounts.count(classOf[java.lang.Integer])} Integers in ${held.totalSize} B of reached sets")
    } shouldBe empty
  }

  it should "hold a recorded film's best HITS on its record's own title and year, no copy beside it" in {
    import services.identity.measures.Film
    import services.identity.vocabulary.{Answer, Hit}
    IndependentCases.flatMap(1L to 6L) { seed =>
      val corpus = GeneratedIdentityCorpus.generate(seed, normalizer, films = 12, listings = 48)
      val live   = new LiveCorpus(normalizer, PinConstraints(Nil), TitleDecorations.None)
      live.seen(corpus.listings, new StoredRecords(corpus.lookups))
      val records = heldField[LiveCorpus.FilmMap[Answer[Option[Film]]]](live, "records")
      val hits    = heldField[LiveCorpus.FilmMap[Map[CandidateQuery, Hit]]](live, "bestHits")
      val recorded = hits.collect { case (id, byQuery) if records.get(id).exists(_.answered.flatten.isDefined) => byQuery.values }.flatten.toSeq
      val films    = records.values.flatMap(_.answered.flatten).toSeq
      val beside   = Footprint.of(recorded*).subtract(Footprint.of(films*))
      Seq(classOf[String], classOf[Some[?]]).flatMap(kind => Option.when(beside.getClassCounts.count(kind) > 0)(
        s"seed $seed: ${beside.getClassCounts.count(kind)} ${kind.getSimpleName}s held by ${recorded.size} hits beside their records"))
    } shouldBe empty
  }
}
