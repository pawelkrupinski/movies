package services.identity.vocabulary

/**
 * Which store observations each of a model's questions read — a candidate query, a film's record,
 * a listing's detail page — so that when new content is filed under a key (a TMDB document whose
 * value changed: `TmdbStore.onChanged`; or a venue page read anew: the worker's `services.identityvenuepages.VenuePageIndex`), the model re-reads
 * exactly the questions that read it ([[changedBy]]).
 *
 * Filled while the model asks (the source that reads the store names the question -- the batch adapter's store,
 * `StoredTmdbLookups.fetch`, each question of its round in turn -- and the store's readers name the keys); a live ask
 * filing an answer, on the thread it is asked on, is named as its question's too: the question being asked is each
 * thread's own. A model batch asks each question once (`BatchAnswers`), so two asks of one question never
 * file over each other. A question read again is filed again, so a key it no longer reads is dropped
 * when its question is next asked ([[forget]]). Its fetch's position on the change feed ([[position]]) is when it is read
 * from: a change after it wakes the question, though the question's own ask came later.
 */
class ObservationReads private[identity] (keysOf: java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked]) {
  import ObservationReads.{Asked, Change, Readers}
  def this() = this(new java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked]())
  private val asking  = new ThreadLocal[Option[Question]] { override def initialValue() = None }
  // Each key's readers under ONE string of it: the stores build a key afresh on every read (`TmdbStore.keyOf`, a venue
  // page's), and a question's set held the copy its own read made -- one string per (question, key) pair, the same
  // document named by every question reading it: on PL's model ~16% of the live set (JFR old-object samples, 2026-11-16).
  // Both maps are concurrent, each entry an immutable value swapped atomically (compute): the threads a fetch's round
  // asks on file side by side, no monitor around them. A key's readers are filed before its question's keys, and a
  // question's keys dropped before its readers: in a race the index wakes a question once too often, never too rarely.
  private val readers = new java.util.concurrent.ConcurrentHashMap[String, Readers]()
  // One clock for when each question's fetch began and when each change was announced: a change wakes only the questions
  // fetched before it, which read the document as it was.
  private val ticks = new java.util.concurrent.atomic.AtomicLong()

  /** The change feed's position now: a question its fetch reads from here ([[asking]]) is woken by every change announced
   *  after it -- one between a round's batched read of the store and the question's own ask too. */
  def position(): Long = ticks.get()

  /** Run `body` as the asking of `question`, its fetch begun now: every key this thread reads meanwhile is that question's. */
  def asking[A](question: Question)(body: => A): A = asking(question, ticks.incrementAndGet())(body)

  /** [[asking]] of a search, a film's record or a venue's page, from the feed's position `at` (by default the fetch
   *  beginning now): the questions a source names by what they ask, not by [[Question]]. */
  def askingSearch[A](query: CandidateQuery, at: Long = ticks.incrementAndGet())(body: => A): A = asking(Question.Candidate(query), at)(body)
  def askingRecord[A](tmdbId: Int, at: Long = ticks.incrementAndGet())(body: => A): A          = asking(Question.FilmRecord(tmdbId), at)(body)
  def askingPage[A](page: models.ListingKey, at: Long = ticks.incrementAndGet())(body: => A): A = asking(Question.VenuePage(page), at)(body)

  /** Run `body` as the asking of `question`, read from the feed's position `at` ([[position]], taken as its fetch began):
   *  every key this thread reads meanwhile is that question's, and a change announced after `at` wakes it. */
  def asking[A](question: Question, at: Long)(body: => A): A = {
    forget(question)
    keysOf.put(question, new Asked(at, Set.empty))
    val outer = asking.get
    asking.set(Some(question))
    try body finally asking.set(outer)
  }

  /** The store read `key` for the question this thread is asking, if any. Every store read of a model passes here, so
   *  it builds no closure or option of its own, and a key its question already read files nothing (`SearchFilingsSpec`'s
   *  heap budget): only a key new to the question is filed, its entries swapped by compute. */
  def read(key: String): Unit = {
    val question = asking.get
    if (question.isDefined) {
      val asked = keysOf.get(question.get)
      if (asked == null || !asked.reads(key)) filed(question.get, key)
    }
  }

  // No closure per filing: each holder's set swapped by compare-and-set, the maps' entries made by shared functions. A
  // key's holder dropped once empty (forget) may have just been filed into: filed again into the one now in the map.
  private def filed(question: Question, key: String): Unit = {
    var held = readers.computeIfAbsent(key, ObservationReads.NewReaders)
    held.add(question)
    while (readers.get(key) ne held) { held = readers.computeIfAbsent(key, ObservationReads.NewReaders); held.add(question) }
    // The question's entry is the one computeIfAbsent returns, never a get after a put: a forget (the question asked anew on
    // another thread) between the two left null. A forget after it leaves this filing in a detached entry: filed again into
    // the one now in the map, so the filing wins -- the question is being asked here now, its keys are tracked.
    var asked = keysOf.computeIfAbsent(question, ObservationReads.NewAsked)
    asked.add(held.key)
    while (keysOf.get(question) ne asked) { asked = keysOf.computeIfAbsent(question, ObservationReads.NewAsked); asked.add(held.key) }
  }

  /** Drop what `question` read: it is being asked anew. */
  def forget(question: Question): Unit =
    Option(keysOf.remove(question)).foreach(_.keys.foreach { key =>
      val held = readers.get(key)
      if (held != null) { held.remove(question); readers.computeIfPresent(key, ObservationReads.DropEmpty) }
    })

  /** New content was filed (under the key the caller pairs it with), now: by the question this thread is asking, if it
   *  is asking one. */
  def changed(): Change = Change(ticks.incrementAndGet(), asking.get, filed = asking.get.isDefined)
  /** New content, now, filed by no question's ask: a venue page read, a sweep's re-fetch. */
  def announced(): Change = Change(ticks.incrementAndGet(), None, filed = false)

  /** The readers of `key` now. */
  private def readersOf(key: String): Set[Question] = Option(readers.get(key)).fold(Set.empty[Question])(_.questions)

  /** The questions whose answers new content under `keys` can change: every question that reads one. */
  def changedBy(keys: Iterable[String]): AnswersChanged = answersOf(keys.flatMap(readersOf).toSet)

  /** The questions whose answers each change can have changed: those that read its key and whose fetch began before it,
   *  but not the one that filed its newest content -- it has read what the key holds -- unless the model still `holdsOpen` it
   *  (holds it unanswered: [[IncrementalResolver.holdsOpen]]), and, for a change no question filed, every reader. The
   *  model holds a question's answer in more than one place: a family's resolve asks a film's record for itself
   *  (`CandidateGeneration.records`) while the corpus holds the record it read before, and the family's live ask filing
   *  it left the corpus's gap open for good -- every later filing of it the same content, announced to no one (Main
   *  #2712, #2716, #2717: 359 UK records, the 2013 "Catching Fire" among them, never read after a TMDB outage). A question
   *  the model holds open is woken whatever its position: its read here can be newer than the model's copy (the batch
   *  adapter reads a gap back after its live ask filed it, `StoredFirstLookups.fetch`; Main #3325). */
  def changedBy(changes: Map[String, Change], holdsOpen: Question => Boolean = _ => false): AnswersChanged =
    answersOf(changes.toSeq.flatMap { case (key, change) =>
      readersOf(key).filter(question =>
        !change.filed || holdsOpen(question) ||
          (Option(keysOf.get(question)).forall(_.at < change.at) && !change.newestFiler.contains(question)))
    }.toSet)

  private def answersOf(questions: Set[Question]): AnswersChanged =
    AnswersChanged(
      questions.collect { case Question.Candidate(query) => query },
      questions.collect { case Question.FilmRecord(id) => id },
      questions.collect { case Question.VenuePage(listing) => listing })

  /** Has `question` been asked and not forgotten since: are the keys it read tracked? */
  def tracks(question: Question): Boolean = keysOf.containsKey(question)

  /** How many keys it tracks: the index a model's questions keep over the store. */
  def keys: Int = readers.size

  /** How many distinct string objects its index holds its keys in: one a key, whichever questions read it. */
  private[identity] def keyObjects: Int = {
    import scala.jdk.CollectionConverters._
    val held = java.util.Collections.newSetFromMap(new java.util.IdentityHashMap[String, java.lang.Boolean]())
    readers.keySet.asScala.foreach(held.add); keysOf.values.asScala.foreach(_.keys.foreach(held.add))
    held.size
  }

  /** Every key some question reads now — what the store's sweep must keep (`TmdbStoreSweep`). */
  def trackedKeys: Set[String] = { import scala.jdk.CollectionConverters._; readers.keySet.asScala.toSet }
}

object ObservationReads {
  /** The questions reading one key, under the one string of the key every question's [[Asked]] names: an immutable value,
   *  replaced whole. */
  private final class Readers(val key: String) {
    private val held = new java.util.concurrent.atomic.AtomicReference[Set[Question]](Set.empty)
    def questions: Set[Question] = held.get
    def add(question: Question): Unit = { var was = held.get; while (!was(question) && !held.compareAndSet(was, was + question)) was = held.get }
    def remove(question: Question): Unit = { var was = held.get; while (was(question) && !held.compareAndSet(was, was - question)) was = held.get }
  }
  private val NewReaders: java.util.function.Function[String, Readers] = key => new Readers(key)
  /** A key's holder dropped once no question reads it. */
  private val DropEmpty: java.util.function.BiFunction[String, Readers, Readers] = (_, held) => if (held.questions.isEmpty) null else held

  private val NewAsked: java.util.function.Function[Question, Asked] = _ => new Asked(0L, Set.empty)

  /** When a question began asking, and the keys it read: a set swapped by compare-and-set. */
  private[identity] final class Asked(val at: Long, initial: Set[String]) {
    private val held = new java.util.concurrent.atomic.AtomicReference[Set[String]](initial)
    def keys: Set[String] = held.get
    def reads(key: String): Boolean = held.get.contains(key)
    def add(key: String): Unit = { var was = held.get; while (!was(key) && !held.compareAndSet(was, was + key)) was = held.get }
  }

  /** A key's change: announced at `at` (the latest of several merged), its newest content filed by `newestFiler`'s own
   *  ask, when every announcement of it was `filed` by a question; a change anyone else announced wakes every reader.
   *  Merged, only the newer filing's filer is kept: an earlier filer read content the newer filing replaced, so it is
   *  woken like any other reader (Main #2716: excusing every filer left one holding a superseded search). */
  final case class Change(at: Long, newestFiler: Option[Question], filed: Boolean) {
    def merge(other: Change): Change =
      Change(at max other.at, if (other.at >= at) other.newestFiler else newestFiler, filed && other.filed)
  }

  /** An index of the searches alone (`agreement.SearchFilings`): a record or a page asked under it names nothing. */
  def ofSearches(): ObservationReads = new ObservationReads {
    override def asking[A](question: Question, at: Long)(body: => A): A = question match {
      case _: Question.Candidate => super.asking(question, at)(body)
      case _                     => body
    }
  }

  /** Reads nothing: a reader nobody tracks -- nor any question it asks, whose keys would be held for no one. */
  val Untracked: ObservationReads = new ObservationReads {
    override def read(key: String): Unit = ()
    override def asking[A](question: Question, at: Long)(body: => A): A = body
  }
}
