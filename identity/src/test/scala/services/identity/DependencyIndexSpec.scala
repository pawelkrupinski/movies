package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{SearchFilingShadow, VerdictIndex}

import scala.collection.mutable
import scala.util.Random
import services.identity.vocabulary.{CandidateQuery, Dependency, Memo, ObservationReads, Question, VoterFamily}

/** The one dependency index (docs/design/identity-no-drift.md, "One dependency index"), as a property over random
 *  receipts and random changes of EVERY kind: a dependency change puts every entry that read it into the next pass — a
 *  filed one through the dirty index ([[Memo.clean]]), one no filing announces (the year, an attempt) through the push
 *  index ([[Memo.moved]]) — and a pushed change reaches no other entry: none that never read it, none that read it as it
 *  reads now. */
class DependencyIndexSpec extends AnyFlatSpec with Matchers {
  private val universe: IndexedSeq[Dependency] = IndexedSeq(
    Dependency.Answer(Question.Family(VoterFamily.Imdb, "title|Lalka")),
    Dependency.Answer(Question.Family(VoterFamily.Wiki, "record|Q1")),
    Dependency.Attempted(Question.Record(913760)),
    Dependency.Attempted(Question.Find("tt1")),
    Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.FilmRecord(913760)),
    Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Cast, Question.FilmRecord(7)),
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
    failures shouldBe empty
  }

  "a pushed change" should "visit only the entries whose receipt names it, and leave every other checked" in {
    val memo  = new Memo[String, Entry](_.reads, _.readsTmdb, VerdictIndex.pushed)
    val tried = Dependency.Attempted(Question.Record(913760))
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
    memo.readersOf(tried) shouldBe Set("same")
    memo.readersOf(Dependency.Year) shouldBe empty
  }

  /** One random history of TMDB searches, each reading store documents (docs/design/search-filing-ids.md, 2.2): its
   *  ROOT (two searches share each, as an IMDb title's suggestions are shared) and the HITS its root lists now, so what
   *  lies below a search moves with its root. Receipts name searches; a document filed names the searches that read it
   *  ([[SearchFilingShadow.searchesReading]]), and a pass reads again ONLY the receipts a search they name was filed for
   *  since their check — the per-search filings deciding, as stage 2 will. A restart now and then starts a new index,
   *  the receipts trusted as stored and their searches asked once and filed ([[SearchFilingShadow.primed]]); the process
   *  before it may have filed a document its last pass never read (prod, 2026-12-01/02: six such receipts). */
  private final class SearchHistory(seed: Long) {
    val random   = new Random(seed)
    val searches = IndexedSeq.tabulate(6)(i => CandidateQuery.Title(s"s$i"))
    val values   = mutable.Map.from((0 until 3).map(i => s"root:$i" -> 0) ++ (0 until 6).map(i => s"hit:$i" -> 0))
    var version  = 0L
    private def rootOf(i: Int) = s"root:${i % 3}"
    private def hitsOf(i: Int) = Seq((values(rootOf(i)) + i) % 6, (values(rootOf(i)) + 2 * i) % 6).distinct.map(h => s"hit:$h")
    private def documentsOf(i: Int) = rootOf(i) +: hitsOf(i)
    /** The search's answer as it reads now: a digest of every document it reads. */
    def answer(query: CandidateQuery): Long = documentsOf(searches.indexOf(query)).map(d => s"$d=${values(d)}").mkString(",").##.toLong
    var reads: ObservationReads = null
    var shadow: SearchFilingShadow = null
    var memo: Memo[String, Entry] = null
    /** Is the next pass the first since a boot? */
    var first = false
    /** `query` asked through the index: its answer, each document it read filed under it. */
    def ask(query: CandidateQuery): Long = reads.asking(Question.Candidate(query)) { documentsOf(searches.indexOf(query)).foreach(reads.read); answer(query) }
    private def search(query: CandidateQuery): Dependency = Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))
    private def tell(filing: String)(each: CandidateQuery => Unit): Unit = Dependency.searchOf(filing).foreach(each)
    /** A worker's boot: a new index, the receipts kept as stored and trusted at the version. */
    def boot(kept: Seq[(String, Entry)]): Unit = {
      reads = new ObservationReads
      first = true
      // a search filed itself (SearchFilingShadow.primed): at the version before it, as any document's filing
      shadow = new SearchFilingShadow(reads, query => { val _ = ask(query) }, query => shadow.filed(Seq(query), version), new SearchFilingShadow.Sink {
        def reached(): Unit = (); def missed(receipt: String, query: CandidateQuery, at: Long): Unit = () })
      memo = new Memo[String, Entry](_.reads, _.readsTmdb, VerdictIndex.pushed, held = tell(_)(shadow.held), released = tell(_)(shadow.released))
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
      shadow.primed(first)
      first = false
      val document = values.keys.toSeq.sorted.apply(random.nextInt(values.size))
      if (random.nextBoolean()) values(document) += 1 + random.nextInt(2)
      shadow.filed(shadow.searchesReading(document).filter(query => memo.reads(Dependency.searchId(query))), version)
      version += 1
      val wrong = memo.keys.toSeq.sorted.flatMap { key =>
        val entry = memo.get(key).get
        val at    = memo.checked(key).fold(version)(_._2)
        val named = entry.reads.keys.collect { case Dependency.Lookup(_, _, Question.Candidate(query)) => query }.toSeq
        val missed = named.filter(query => entry.reads(search(query)) != answer(query) && !shadow.reached(query, at))
        // as the stage's dirty index reads it: each search filed since read again, the first that moved deciding it again whole
        val filed = named.filter(shadow.reached(_, at))
        if (filed.nonEmpty) {
          if (!filed.forall(query => entry.reads(search(query)) == ask(query))) memo.put(key, Entry(named.map(query => search(query) -> ask(query)).toMap))
          memo.check(key, 0L, version)
        }
        missed.headOption.map(query => s"$key read $query, whose answer moved with $document, yet no filing of its own reached it")
      }.headOption
      if (random.nextInt(6) == 0) record(s"e${random.nextInt(12)}")
      shadow.pruned(query => memo.reads(Dependency.searchId(query)))
      wrong
    }
  }

  "per-search filings" should "reach every receipt whose search moved, through its root or any document below it, a restart between" in {
    val failures = (1L to 200L).flatMap { seed =>
      val history = new SearchHistory(seed)
      Iterator.continually(history.step()).take(60).collectFirst { case Some(why) => s"seed $seed: $why" }
    }
    failures shouldBe empty
  }

  they should "reach no receipt that names only another search, the converse the shared id never kept" in {
    val history = new SearchHistory(1L)
    history.memo.keys.toSeq.foreach(history.memo.remove)
    val (a, b) = (history.searches(0), history.searches(1))   // different roots: s0 reads root:0, s1 root:1
    history.memo.put("names-b", Entry(Map(Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(b)) -> history.ask(b))))
    history.memo.check("names-b", 0L, history.version)
    val _ = history.ask(a)
    val atB = history.version
    history.values("root:0") += 1
    history.shadow.filed(history.shadow.searchesReading("root:0"), history.version)
    history.version += 1
    history.shadow.reached(a, atB) shouldBe true
    history.shadow.reached(b, atB) shouldBe false
    // and the shared id, filed as any search is, reaches it all the same
    history.memo.reads(Dependency.QueryFiled) shouldBe true
  }
}
