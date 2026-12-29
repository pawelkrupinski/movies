package services.identity

import models.{Helios, KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import services.identity.vocabulary.{CandidateQuery, Dependency, Question}
import ratchets.testsupport.ThePoint.thePoint

/** The family index's query side ([[FamilyIndex]]): which family holds a listing, which families read a lookup or a
 *  context fact, in which a rule fired, its content digest, and which entries a moved input leaves standing. Its
 *  completeness over real slices is the worker's `FamilyIndexCompletenessSpec`. */
class FamilyIndexSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val dune  = FilmTable.F(438631, "Dune", 2021, "Denis Villeneuve", 155)
  private val alien = FilmTable.F(348, "Alien", 1979, "Ridley Scott", 117)
  private val listings = Seq(
    FilmTable.listing(KinoMuza, "Dune", Some(2021), Some("Denis Villeneuve"), Some(155)),
    FilmTable.listing(Helios, "Dune", Some(2021), Some("Denis Villeneuve"), Some(155)),
    FilmTable.listing(KinoMuza, "Alien", Some(1979), Some("Ridley Scott"), Some(117)),
    FilmTable.listing(Helios, "Alien", Some(1979), Some("Ridley Scott"), Some(117)))
  private def built(films: Seq[FilmTable.F]) =
    FamilyIndex.build(listings, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
  private val base = built(Seq(dune, alien))
  private def familyOf(title: String) = base.index.familyOf(listings.find(_.title == title).get.key).get

  // FamilyIndex.RecordingContext: a houses map cut down whole is the whole map read (one ContextRead.Houses), and a listing's
  // evidence the corpus already holds is handed on as that very instance, no read recorded: the member digest holds it.
  "A recording context" should "read a houses map cut down as the whole map, and hand on a listing's cached evidence unrecorded" in {
    val listed   = listings.head
    val evidence = measures.Evidence.of(listed, None, vocabulary.TitleDecorations.None)
    val banners  = Map("met opera" -> "The Metropolitan Opera", "roh" -> "Royal Opera House")
    val corpus   = new CorpusContext {
      def candidate(id: TmdbId)                     = None
      def houses: measures.BannerHouses              = measures.BannerHouses(banners)
      def houseRanking                              = Map.empty
      def titleGroup(key: String)                   = Nil
      def wholeTitle(sanitised: String)             = false
      def segmentSpread(sanitised: String)          = 0
      def reachedBy(key: String)                    = Nil
      def ranked(query: CandidateQuery)             = None
      override def evidenceOf(listing: measures.Listing) = Option.when(listing.key == listed.key)(evidence)
    }
    val recording = new FamilyIndex.RecordingContext(corpus)
    recording.houses.of.removed("roh") shouldBe Map("met opera" -> "The Metropolitan Opera")
    recording.reads.keySet shouldBe Set(FamilyIndex.ContextRead.Houses)
    thePoint {
      recording.evidenceOf(listed).exists(_ eq evidence) shouldBe true
      recording.reads.keySet shouldBe Set(FamilyIndex.ContextRead.Houses)
    }
  }

  "A family index" should "hold one entry per family, each member's take and the rules that decided it" in {
    base.apart shouldBe empty
    base.index.entries should have size 2
    familyOf("Dune").members.keySet shouldBe listings.filter(_.title == "Dune").map(_.key).toSet
    familyOf("Dune").takes.values.toSet shouldBe Set(Some("tmdb:438631"))
    familyOf("Alien").takes.values.toSet shouldBe Set(Some("tmdb:348"))
    val rule = familyOf("Dune").rules.values.flatten.find(_.value.startsWith("accept:")).get
    thePoint {
      base.index.firing(rule) should contain(familyOf("Dune"))
    }
  }

  it should "name the families that read a lookup or a context fact" in {
    // its title's search, asked of the lookups; the record it found, read off the corpus's context
    val searches = familyOf("Dune").answers.keySet.collect { case d @ Dependency.Lookup(_, _, Question.Candidate(_)) => d }
    searches should not be empty
    searches.foreach(search => base.index.readersOf(search) shouldBe Seq(familyOf("Dune")))
    base.index.readersOf(FamilyIndex.ContextRead.Record(TmdbId(438631))) shouldBe Seq(familyOf("Dune"))
  }

  it should "digest equal reads equally, and read again as standing against its own corpus" in {
    built(Seq(dune, alien)).index.entries.map(_.digest) shouldBe base.index.entries.map(_.digest)
    base.index.stale(FamilyIndex.now(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned, base)) shouldBe empty
  }

  it should "leave standing exactly the families whose reads did not move" in {
    // Dune's record moves (its runtime), as the corpus's context answers it; Alien read nothing of it
    val moved = Seq(dune.copy(runtime = 156), alien)
    val stale = base.index.stale(FamilyIndex.now(listings, new FilmTable(moved, normalizer), normalizer, ResolveInputs.Unpinned, built(moved)))
    stale.map(_._1) shouldBe Seq(familyOf("Dune"))
    stale.head._2 should contain(FamilyIndex.ContextRead.Record(TmdbId(438631)).id)
  }

  it should "decide which reads moved over the answers read again, asking no lookup itself" in {
    val now    = FamilyIndex.now(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned, base)
    val entry  = familyOf("Dune")
    val search = entry.answers.keys.collectFirst { case d @ Dependency.Lookup(_, _, Question.Candidate(_)) => d }.get
    entry.answersIn(now) shouldBe entry.answers.map { case (dependency, d) => dependency -> Some(d) }
    entry.movedAgainst(now, entry.answersIn(now)) shouldBe empty
    entry.movedAgainst(now, entry.answersIn(now).updated(search, Some(entry.answers(search) + 1))) shouldBe Seq(Dependency.encode(search))
    entry.movedAgainst(now, entry.answersIn(now) - search) shouldBe Seq(Dependency.encode(search))
  }

  it should "replay a family from its recorded reads alone, and refuse a read it does not hold" in {
    val kept = FamilyIndex.build(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned, kept = FamilyIndex.Kept.Values)
    kept.index.entries.zip(kept.recorded).foreach { case (entry, recorded) =>
      FamilyIndex.replayAlone(recorded, normalizer, ResolveInputs.Unpinned) shouldBe entry.takes
    }
    val dunes = kept.recorded.find(_.members.exists(_.title == "Dune")).get
    thePoint {
      an[FamilyIndex.Unindexed] should be thrownBy FamilyIndex.replayAlone(dunes.copy(answers = Map.empty), normalizer, ResolveInputs.Unpinned)
    }
  }

  it should "name each context read by an id that parses back to it" in {
    val readsAll = base.index.entries.flatMap(_.context.keys)
    readsAll should not be empty
    readsAll.foreach(read => FamilyIndex.ContextRead.parse(read.id) shouldBe Some(read))
  }

  it should "digest a member as the model reads it: a showtime or a poster moves nothing, a year does" in {
    val dune   = listings.head
    val digest = FamilyIndex.modelDigest(dune)
    FamilyIndex.modelDigest(dune.copy(poster = Some("https://example.org/p.jpg"))) shouldBe digest
    FamilyIndex.modelDigest(dune.copy(year = Some(2022))) should not be digest
  }

  it should "name every kind of context read by its readable id, and parse each id back" in {
    import FamilyIndex.ContextRead.*
    val named = Seq[(FamilyIndex.ContextRead[?], String)](
      Record(TmdbId(7))                   -> "record|7",
      House("Helios")                     -> "house|Helios",
      Houses                              -> "houses",
      HouseRanking                        -> "house-ranking",
      TitleGroup("dune")                  -> "group|dune",
      WholeTitle("dune")                  -> "whole|dune",
      SegmentSpread("dune")               -> "spread|dune",
      ReachedBy("dune")                   -> "reached|dune",
      Ranked(CandidateQuery.Title("dune")) -> "ranked|t:dune")
    named.foreach { case (read, id) => read.id shouldBe id }
    named.foreach { case (read, id) => FamilyIndex.ContextRead.parse(id) shouldBe Some(read) }
    FamilyIndex.ContextRead.parse("record|x") shouldBe None
    FamilyIndex.ContextRead.parse("nothing") shouldBe None
  }

  it should "name an entry by its smallest member" in {
    val entry = familyOf("Dune")
    entry.name shouldBe entry.members.keys.map(_.toString).min
    entry.copy(members = Map.empty).name shouldBe ""
  }

  it should "name each moved input by its kind: member, pins, block key" in {
    val now   = FamilyIndex.now(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned, base)
    val entry = familyOf("Dune")
    val keys  = entry.members.keySet
    entry.movedAgainst(now.copy(listingOf = _ => None), entry.answersIn(now)).toSet shouldBe keys.map(key => s"member|$key")
    entry.copy(pins = Set("pin-1")).movedAgainst(now, entry.answersIn(now)) shouldBe Seq("pins")
    val outsider = familyOf("Alien").members.keySet
    val shared   = entry.blockKeys.head
    entry.movedAgainst(now.copy(blockKeyHolders = _ => outsider), entry.answersIn(now)).toSet shouldBe entry.blockKeys.map("block|" + _)
    entry.movedAgainst(now.copy(blockKeyHolders = key => if key == shared then outsider else keys), entry.answersIn(now)) shouldBe Seq("block|" + shared)
  }

  it should "name the read a replay did not hold, by its id" in {
    val kept  = FamilyIndex.build(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned, kept = FamilyIndex.Kept.Values)
    val dunes = kept.recorded.find(_.members.exists(_.title == "Dune")).get
    val noContext = the[FamilyIndex.Unindexed] thrownBy FamilyIndex.replayAlone(dunes.copy(context = Map.empty), normalizer, ResolveInputs.Unpinned)
    dunes.context.keys.map(_.id) should contain(noContext.read)
    noContext.getMessage shouldBe s"a read the family index does not hold: ${noContext.read}"
    val noAnswers = the[FamilyIndex.Unindexed] thrownBy FamilyIndex.replayAlone(dunes.copy(answers = Map.empty), normalizer, ResolveInputs.Unpinned)
    dunes.answers.keys.map(Dependency.encode) should contain(noAnswers.read)
    val noDetail = the[FamilyIndex.Unindexed] thrownBy FamilyIndex.replayAlone(dunes.copy(detailed = Map.empty), normalizer, ResolveInputs.Unpinned)
    dunes.members.map(l => s"has-detail|${l.key}") should contain(noDetail.read)
  }

  it should "answer a replay's lookups from nothing but its recorded answers: an ask reaching the source behind them fails" in {
    val dune = listings.head
    Seq[() => Any](() => FamilyIndex.Unasked.hasDetail(dune), () => FamilyIndex.Unasked.detail(dune),
      () => FamilyIndex.Unasked.candidates(CandidateQuery.Title("dune")), () => FamilyIndex.Unasked.film(TmdbId(438631))).foreach { ask =>
      the[IllegalStateException] thrownBy ask() should have message "a replay reads its recorded answers only"
    }
  }

  it should "build the same index over a thread pool as serially" in {
    val pooled = FamilyIndex.build(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned, threads = 2)
    pooled.index.entries.map(_.digest) shouldBe base.index.entries.map(_.digest)
    pooled.index.entries.map(_.takes) shouldBe base.index.entries.map(_.takes)
  }

  it should "answer every kind of read through a recording context as the corpus does, recording what it answered" in {
    import FamilyIndex.ContextRead.*
    val corpus    = IdentityResolver.contextOf(listings, new FilmTable(Seq(dune, alien), normalizer), normalizer, ResolveInputs.Unpinned)
    val recording = new FamilyIndex.RecordingContext(corpus)
    val title     = base.index.entries.flatMap(_.context.keys).collectFirst { case TitleGroup(key) => key }
    val query     = CandidateQuery.Title("dune")
    recording.candidate(TmdbId(438631)) shouldBe corpus.candidate(TmdbId(438631))
    recording.houseRanking shouldBe corpus.houseRanking
    recording.titleGroup("dune") shouldBe corpus.titleGroup("dune")
    recording.wholeTitle("dune") shouldBe corpus.wholeTitle("dune")
    recording.segmentSpread("dune") shouldBe corpus.segmentSpread("dune")
    recording.reachedBy("dune") shouldBe corpus.reachedBy("dune")
    recording.ranked(query) shouldBe corpus.ranked(query)
    recording.houses.of.get("Helios") shouldBe corpus.houses.of.get("Helios")
    recording.houses.of.toSeq shouldBe corpus.houses.of.toSeq
    recording.houses.of.removed("Helios") shouldBe corpus.houses.of.removed("Helios")
    recording.houses.of.updated("Helios", "x") shouldBe corpus.houses.of.updated("Helios", "x")
    recording.values.keySet shouldBe Set[FamilyIndex.ContextRead[?]](Record(TmdbId(438631)), HouseRanking, TitleGroup("dune"), WholeTitle("dune"),
      SegmentSpread("dune"), ReachedBy("dune"), Ranked(query), House("Helios"), Houses)
    recording.values.keys.foreach(read => read.digestIn(corpus) shouldBe recording.reads(read))
    title should not be empty
  }

  it should "find the families holding a block key, a rule, a context read, and none for a key nobody holds" in {
    val dunes = familyOf("Dune")
    val key   = dunes.blockKeys.head
    base.index.holdersOf(key) should contain(dunes)
    base.index.holdersOf("no such key") shouldBe Nil
    base.index.readersOf(FamilyIndex.ContextRead.House("no such banner")) shouldBe Nil
    base.index.rules shouldBe base.index.entries.flatMap(_.rules.values.flatten).toSet
    FamilyIndex.blockKeyHolders(base.index)(key) should contain allElementsOf dunes.members.keySet
    FamilyIndex.blockKeyHolders(base.index)("no such key") shouldBe Set.empty
  }
}
