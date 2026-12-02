package services.identity.vocabulary

/**
 * Which store observations each of a model's questions read — a candidate query, a film's record,
 * a listing's detail page — so that when new content is filed under a key (a TMDB document whose
 * value changed: `TmdbStore.onChanged`; or a venue page read anew: the worker's `services.identityvenuepages.VenuePageIndex`), the model re-reads
 * exactly the questions that read it ([[changedBy]]).
 *
 * Filled while the model asks ([[TrackedLookups]] names the question, the store's readers name the
 * keys) — on the model's thread, or on the threads a fetch's round asks on: the question being asked is
 * each thread's own. A model batch asks each question once (`BatchAnswers`), so two asks of one question never
 * file over each other. A question read again is filed again, so a key it no longer reads is dropped
 * when its question is next asked ([[forget]]). Its fetch's position on the change feed ([[position]]) is when it is read
 * from: a change after it wakes the question, though the question's own ask came later.
 */
class ObservationReads {
  import ObservationReads.{Asked, Change, Readers}
  private val asking  = new ThreadLocal[Option[Question]] { override def initialValue() = None }
  // Each key's readers under ONE string of it: the stores build a key afresh on every read (`TmdbStore.keyOf`, a venue
  // page's), and a question's set held the copy its own read made -- one string per (question, key) pair, the same
  // document named by every question reading it: on PL's model ~16% of the live set (JFR old-object samples, 2026-11-16).
  // Both maps are concurrent, each entry an immutable value swapped atomically (compute): the threads a fetch's round
  // asks on file side by side, no monitor around them. A key's readers are filed before its question's keys, and a
  // question's keys dropped before its readers: in a race the index wakes a question once too often, never too rarely.
  private val readers = new java.util.concurrent.ConcurrentHashMap[String, Readers]()
  private val keysOf  = new java.util.concurrent.ConcurrentHashMap[Question, Asked]()
  // One clock for when each question's fetch began and when each change was announced: a change wakes only the questions
  // fetched before it, which read the document as it was.
  private val ticks = new java.util.concurrent.atomic.AtomicLong()

  /** The change feed's position now: a question its fetch reads from here ([[asking]]) is woken by every change announced
   *  after it -- one between a round's batched read of the store and the question's own ask too. */
  def position(): Long = ticks.get()

  /** Run `body` as the asking of `question`, its fetch begun now: every key this thread reads meanwhile is that question's. */
  def asking[A](question: Question)(body: => A): A = asking(question, ticks.incrementAndGet())(body)

  /** Run `body` as the asking of `question`, read from the feed's position `at` ([[position]], taken as its fetch began):
   *  every key this thread reads meanwhile is that question's, and a change announced after `at` wakes it. */
  def asking[A](question: Question, at: Long)(body: => A): A = {
    forget(question)
    keysOf.put(question, Asked(at, Set.empty))
    val outer = asking.get
    asking.set(Some(question))
    try body finally asking.set(outer)
  }

  /** The store read `key` for the question this thread is asking, if any. Every store read of a model passes here, so
   *  it builds no closure or option of its own, and a key its question already read files nothing (`SearchFilingShadowSpec`'s
   *  heap budget): only a key new to the question is filed, its entries swapped by compute. */
  def read(key: String): Unit = {
    val question = asking.get
    if (question.isDefined) {
      val asked = keysOf.get(question.get)
      if (asked == null || !asked.keys.contains(key)) filed(question.get, key)
    }
  }

  private def filed(question: Question, key: String): Unit = {
    val held = readers.compute(key, (named, was) => if (was == null) Readers(named, Set(question)) else was.and(question))
    keysOf.compute(question, (_, asked) => if (asked == null) Asked(0L, Set(held.key)) else asked.copy(keys = asked.keys + held.key))
    ()
  }

  /** Drop what `question` read: it is being asked anew. */
  def forget(question: Question): Unit =
    Option(keysOf.remove(question)).foreach(_.keys.foreach(key => readers.computeIfPresent(key, (_, held) => held.without(question))))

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
   *  #2712, #2716, #2717: 359 UK records, the 2013 "Catching Fire" among them, never read after a TMDB outage). */
  def changedBy(changes: Map[String, Change], holdsOpen: Question => Boolean = _ => false): AnswersChanged =
    answersOf(changes.toSeq.flatMap { case (key, change) =>
      readersOf(key).filter(question =>
        !change.filed || (Option(keysOf.get(question)).forall(_.at < change.at) && (!change.newestFiler.contains(question) || holdsOpen(question))))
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
  private final case class Readers(key: String, questions: Set[Question]) {
    def and(question: Question): Readers = copy(questions = questions + question)
    /** Without `question`; none (null, which drops the key from its map) once no question reads it. */
    def without(question: Question): Readers = { val left = questions - question; if (left.isEmpty) null else copy(questions = left) }
  }

  /** When a question began asking, and the keys it read. */
  private final case class Asked(at: Long, keys: Set[String])

  /** A key's change: announced at `at` (the latest of several merged), its newest content filed by `newestFiler`'s own
   *  ask, when every announcement of it was `filed` by a question; a change anyone else announced wakes every reader.
   *  Merged, only the newer filing's filer is kept: an earlier filer read content the newer filing replaced, so it is
   *  woken like any other reader (Main #2716: excusing every filer left one holding a superseded search). */
  final case class Change(at: Long, newestFiler: Option[Question], filed: Boolean) {
    def merge(other: Change): Change =
      Change(at max other.at, if (other.at >= at) other.newestFiler else newestFiler, filed && other.filed)
  }

  /** Reads nothing: a reader nobody tracks. */
  val Untracked: ObservationReads = new ObservationReads { override def read(key: String): Unit = () }
}
