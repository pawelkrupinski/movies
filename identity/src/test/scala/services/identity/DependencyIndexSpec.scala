package services.identity

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{SearchFilings, VerdictIndex}

import scala.collection.mutable
import scala.util.Random
import services.identity.vocabulary.{CandidateQuery, Dependency, Memo, ObservationReads, Question, VoterFamily}
import tools.ThePoint.thePoint

/** The one dependency index (docs/design/identity-no-drift.md, "One dependency index"), as a property over random
 *  receipts and random changes of EVERY kind: a dependency change puts every entry that read it into the next pass — a
 *  filed one through the dirty index ([[Memo.clean]]), one no filing announces (the year, an attempt) through the push
 *  index ([[Memo.moved]]) — and a pushed change reaches no other entry: none that never read it, none that read it as it
 *  reads now. */
class DependencyIndexSpec extends AnyFlatSpec with Matchers {
  private val universe: IndexedSeq[Dependency] = IndexedSeq(
    Dependency.Answer(Question.Family(VoterFamily.Imdb, "title|Lalka")),
    Dependency.Answer(Question.Family(VoterFamily.Wiki, "record|Q1")),
    Dependency.Attempted(Question.Record(TmdbId(913760))),
    Dependency.Attempted(Question.Find(ImdbId("tt1"))),
    Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(913760))),
    Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Cast, Question.FilmRecord(TmdbId(7))),
    Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(CandidateQuery.Title("lalka"))),
    Dependency.Lookup(Dependency.Via.Venues, Dependency.Aspect.Answer,
      Question.VenuePage(models.ListingKey.Published("Kino Muza", "Lalka", Some(2025), Nil))),
    Dependency.Year)

  private final case class Entry(reads: Map[Dependency, Long])

  /** One random history: entries recorded over the inputs, then inputs moved (or filed again unchanged) one at a time,
   *  each pass deciding again what the index does not call clean, as the stage does. */
  private final class History(seed: Long) {
    val random   = new Random(seed)
    val inputs   = mutable.Map.from(universe.map(_ -> random.nextInt(3).toLong))
    val filings  = mutable.ArrayBuffer.empty[(Long, String)]
    var version  = 0L
    val memo     = new Memo[String, Entry](_.reads, _.readsTmdb, VerdictIndex.pushed)
    val filedSince: Long => Option[Set[String]] = since => Some(filings.iterator.collect { case (at, id) if at > since => id }.toSet)
    def record(key: String): Unit = {
      val reads = universe.filter(_ => random.nextInt(3) == 0)
      memo.put(key, Entry(reads.map(read => read -> inputs(read)).toMap))
      memo.check(key, 0L, version)
    }
    (0 until 30).foreach(i => record(s"e$i"))
    def stands(key: String): Boolean = memo.get(key).exists(memo.stands(_, inputs.get))

    /** One input changed — or filed again as it was — delivered as the worker delivers its kind. Fails with what the
     *  index got wrong. */
    def step(): Option[String] = {
      val read  = universe(random.nextInt(universe.size))
      val same  = random.nextBoolean()
      if (!same) inputs(read) = inputs(read) + 1 + random.nextInt(2)
      val readers = memo.keys.filter(key => memo.get(key).exists(_.reads.contains(read))).toSet
      val movedFor = readers.filter(key => !stands(key))
      val wasChecked = memo.keys.filter(memo.isChecked).toSet
      val pushedWrong = if (VerdictIndex.pushed(read)) {
        val reached   = memo.moved(_ == read, inputs.get)
        val unchecked = wasChecked -- memo.keys.filter(memo.isChecked)
        if (reached != movedFor.size) Some(s"$read moved for ${movedFor.size} readers, the push index reached $reached")
        else Option.when(!unchecked.subsetOf(movedFor))(s"$read unchecked ${unchecked -- movedFor}, whose read of it did not move")
      } else { version += 1; filings += version -> read.filing; None }
      if (pushedWrong.isDefined) return pushedWrong
      memo.newPass()
      // the next pass: what the index calls clean stands as it is; the rest is read again, and decided again where moved
      val wrong = memo.keys.toSeq.sorted.flatMap { key =>
        val clean = memo.clean(key, 0L, version, filedSince)
        if (!clean) { if (stands(key)) memo.check(key, 0L, version) else record(key) }
        Option.when(clean && !stands(key))(s"$key read $read, which moved, yet the index calls it clean")
      }.headOption
      if (random.nextInt(8) == 0) record(s"e${random.nextInt(30)}")
      wrong
    }
  }

  "the dependency index" should "put every entry that read a dependency into the next pass when it moves, and a pushed change no other" in {
    val failures = (1L to 200L).flatMap { seed =>
      val history = new History(seed)
      Iterator.continually(history.step()).take(60).collectFirst { case Some(why) => s"seed $seed: $why" }
    }
    thePoint {
      failures shouldBe empty
    }
  }

  "a pushed change" should "visit only the entries whose receipt names it, and leave every other checked" in {
    val memo  = new Memo[String, Entry](_.reads, _.readsTmdb, VerdictIndex.pushed)
    val tried = Dependency.Attempted(Question.Record(TmdbId(913760)))
    memo.put("moved", Entry(Map(tried -> 1L, Dependency.Year -> 5L))); memo.check("moved", 0L, 0L)
    memo.put("same", Entry(Map(tried -> 2L))); memo.check("same", 0L, 0L)
    memo.put("none", Entry(Map(universe.head -> 1L))); memo.check("none", 0L, 0L)
    memo.readersOf(tried) shouldBe Set("moved", "same")
    memo.moved(VerdictIndex.isAttempt, Map[Dependency, Long](tried -> 2L).get) shouldBe 1
    Seq("moved", "same", "none").map(memo.isChecked) shouldBe Seq(false, true, true)
    // the year turning: a correction's receipt names no year, and is not read again for it
    memo.check("moved", 0L, 0L)
    memo.moved(_ == Dependency.Year, _ => Some(6L)) shouldBe 1
    Seq("moved", "same", "none").map(memo.isChecked) shouldBe Seq(false, true, true)
    memo.remove("moved")
    thePoint {
      memo.readersOf(tried) shouldBe Set("same")
      memo.readersOf(Dependency.Year) shouldBe empty
    }
  }

  /** One random history of TMDB searches, each reading store documents (docs/design/search-filing-ids.md, 2.2): its
   *  ROOT (two searches share each, as an IMDb title's suggestions are shared) and the HITS its root lists now, so what
   *  lies below a search moves with its root. Receipts name searches; a document filed files, by its own id
   *  ([[Dependency.filing]]), each search that read it ([[SearchFilings.searchesReading]]) a receipt names, and a pass
   *  reads again ONLY the receipts a filing since their check names ([[Memo.clean]]). A restart now and then starts a
   *  new index, the receipts trusted as stored and their searches asked once and filed ([[SearchFilings.primed]]); the
   *  process before it may have filed a document its last pass never read (prod, 2026-12-01/02: six such receipts). */
  private final class SearchHistory(seed: Long) {
    val random   = new Random(seed)
    val searches = IndexedSeq.tabulate(6)(i => CandidateQuery.Title(s"s$i"))
    val values   = mutable.Map.from((0 until 3).map(i => s"root:$i" -> 0) ++ (0 until 6).map(i => s"hit:$i" -> 0))
    var version  = 0L
    /** Every filing, by the version that holds it. */
    private val filings = mutable.ArrayBuffer.empty[(Long, String)]
    private def rootOf(i: Int) = s"root:${i % 3}"
    private def hitsOf(i: Int) = Seq((values(rootOf(i)) + i) % 6, (values(rootOf(i)) + 2 * i) % 6).distinct.map(h => s"hit:$h")
    private def documentsOf(i: Int) = rootOf(i) +: hitsOf(i)
    /** The search's answer as it reads now: a digest of every document it reads. */
    def answer(query: CandidateQuery): Long = documentsOf(searches.indexOf(query)).map(d => s"$d=${values(d)}").mkString(",").##.toLong
    var reads: ObservationReads = null
    var index: SearchFilings = null
    var memo: Memo[String, Entry] = null
    /** Is the next pass the first since a boot? */
    var first = false
    /** `query` asked through the index: its answer, each document it read filed under it. */
    def ask(query: CandidateQuery): Long = { val asked = reads.reading(Question.Candidate(query)); documentsOf(searches.indexOf(query)).foreach(asked); answer(query) }
    def search(query: CandidateQuery): Dependency = Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))
    private def tell(filing: String)(each: CandidateQuery => Unit): Unit = Dependency.searchOf(filing).foreach(each)
    /** `ids` filed: the next version holds them. */
    def file(ids: Iterable[String]): Unit = { version += 1; ids.foreach(id => filings += version -> id) }
    def filedSince(at: Long): Option[Set[String]] = Some(filings.iterator.collect { case (v, id) if v > at => id }.toSet)
    /** A document filed as the family store files it: each search a receipt names that read it, by its own id. */
    def fileDocument(document: String): Unit =
      file(index.searchesReading(document).map(Dependency.searchId).filter(memo.reads))
    /** A worker's boot: a new index, the receipts kept as stored and trusted at the version. */
    def boot(kept: Seq[(String, Entry)]): Unit = {
      reads = new ObservationReads
      first = true
      index = new SearchFilings(reads, query => { val _ = ask(query) }, query => file(Seq(Dependency.searchId(query))))
      memo = new Memo[String, Entry](_.reads, _.readsTmdb, VerdictIndex.pushed, held = tell(_)(index.held), released = tell(_)(index.released))
      kept.foreach { case (key, entry) => memo.put(key, entry); memo.check(key, 0L, version) }
    }
    boot(Nil)
    def record(key: String): Unit = {
      val named = searches.filter(_ => random.nextInt(3) == 0)
      memo.put(key, Entry(named.map(query => search(query) -> ask(query)).toMap))
      memo.check(key, 0L, version)
    }
    (0 until 12).foreach(i => record(s"e$i"))

    /** One document moved (or filed again as it was), then a pass. Fails with a receipt whose search moved unreached. */
    def step(): Option[String] = {
      if (random.nextInt(10) == 0) {
        // the process before files a document after its last pass, then stops: no filing of it reaches the next one
        if (random.nextBoolean()) { val moved = values.keys.toSeq.sorted.apply(random.nextInt(values.size)); values(moved) += 1 }
        boot(memo.keys.toSeq.sorted.map(key => key -> memo.get(key).get))
      }
      memo.newPass()
      index.primed(if (first) services.identity.agreement.AgreementStage.Apply.First else services.identity.agreement.AgreementStage.Apply.Later)
      first = false
      val document = values.keys.toSeq.sorted.apply(random.nextInt(values.size))
      if (random.nextBoolean()) values(document) += 1 + random.nextInt(2)
      fileDocument(document)
      // as the stage's dirty index reads it: each search filed since read again, the first that moved deciding it again whole
      val stands: (Dependency, Long) => Boolean = {
        case (Dependency.Lookup(_, _, Question.Candidate(query)), digest) => digest == answer(query)
        case _                                                            => true
      }
      val wrong = memo.keys.toSeq.sorted.flatMap { key =>
        val entry = memo.get(key).get
        if (memo.clean(key, 0L, version, filedSince, stands)) {
          entry.reads.collectFirst { case (Dependency.Lookup(_, _, Question.Candidate(query)), digest) if digest != answer(query) =>
            s"$key read $query, whose answer moved with $document, yet no filing of its own reached it" }
        } else {
          val named = entry.reads.keys.collect { case Dependency.Lookup(_, _, Question.Candidate(query)) => query }.toSeq
          memo.put(key, Entry(named.map(query => search(query) -> ask(query)).toMap))
          memo.check(key, 0L, version)
          None
        }
      }.headOption
      if (random.nextInt(6) == 0) record(s"e${random.nextInt(12)}")
      index.pruned(query => memo.reads(Dependency.searchId(query)))
      wrong
    }
  }

  "per-search filings" should "reach every receipt whose search moved, through its root or any document below it, a restart between" in {
    val failures = (1L to 200L).flatMap { seed =>
      val history = new SearchHistory(seed)
      Iterator.continually(history.step()).take(60).collectFirst { case Some(why) => s"seed $seed: $why" }
    }
    thePoint {
      failures shouldBe empty
    }
  }

  they should "read again no receipt that names only another search: a search's filing is its own" in {
    val history = new SearchHistory(1L)
    history.memo.keys.toSeq.foreach(history.memo.remove)
    val (a, b) = (history.searches(0), history.searches(1))   // different roots: s0 reads root:0, s1 root:1
    history.memo.put("names-a", Entry(Map(history.search(a) -> history.ask(a))))
    history.memo.put("names-b", Entry(Map(history.search(b) -> history.ask(b))))
    Seq("names-a", "names-b").foreach(history.memo.check(_, 0L, history.version))
    val at = history.version
    history.values("root:0") += 1
    history.fileDocument("root:0")
    val reread = mutable.ArrayBuffer.empty[Dependency]
    thePoint {
      Seq("names-a", "names-b").map(history.memo.clean(_, 0L, history.version, history.filedSince, (read, _) => { reread += read; false })) shouldBe
        Seq(false, true)
      reread.toSeq shouldBe Seq(history.search(a))
      history.filedSince(at) shouldBe Some(Set(Dependency.searchId(a)))
    }
  }
}
