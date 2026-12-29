package services.identity.vocabulary

import models.TmdbId

/**
 * Which store observations each of a model's questions read — a candidate query, a film's record,
 * a listing's detail page — so that when new content is filed under a key (a TMDB document whose
 * value changed: `TmdbStore.onChanged`; or a venue page read anew: the worker's `services.identityvenuepages.VenuePageIndex`), the model re-reads
 * exactly the questions that read it ([[changedBy]]).
 *
 * Filled while the model asks: the source that reads the store begins the [[reading]] of each question it answers (the
 * batch adapter's store, `StoredTmdbLookups.fetch`, each question of its round in turn; a venue's page,
 * `VenueDetails.detail`) and names each key its answer reads through the [[ObservationReads.Reading]] that returns -- a
 * value handed down, no thread's hidden state. A model batch asks each question once (`BatchAnswers`), so two asks of one question never file over each
 * other. A question read again is filed again, so a key it no longer reads is dropped when its question is next asked
 * ([[forget]]). Its fetch's position on the change feed ([[position]]) is the version it read: a change after it wakes
 * the question, whoever filed it (the owner, 2026-12-05: "never allow a relevant fact arriving to be missed"); only a
 * read that began at or after a change observed it.
 *
 * `keeps` says which questions this index keeps: every one, the searches alone ([[ofSearches]]), or none ([[Untracked]]).
 */
class ObservationReads private[identity] (keysOf: java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked],
                                          keeps: ObservationReads.Keeps,
                                          readers: java.util.concurrent.ConcurrentHashMap[String, ObservationReads.Readers]) {
  import ObservationReads.{Asked, Keeps, Readers, Reading}
  private[identity] def this(keysOf: java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked], keeps: ObservationReads.Keeps) =
    this(keysOf, keeps, new java.util.concurrent.ConcurrentHashMap[String, ObservationReads.Readers]())
  def this() = this(new java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked](), ObservationReads.Keeps.Every)
  private[identity] def this(keysOf: java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked]) = this(keysOf, ObservationReads.Keeps.Every)

  /** Does it keep what a venue's page reads? A reader asks before it builds the page's question and key. */
  def keepsPages: Boolean = keeps == Keeps.Every
  // Each key's readers under ONE string of it: the stores build a key afresh on every read (`TmdbStore.keyOf`, a venue
  // page's), and a question's set held the copy its own read made -- one string per (question, key) pair, the same
  // document named by every question reading it: on PL's model ~16% of the live set (JFR old-object samples, 2026-11-16).
  // Both maps are concurrent, each entry an immutable value swapped atomically (compute): the threads a fetch's round
  // asks on file side by side, no monitor around them. A key's readers are filed before its question's keys, and a
  // question's keys dropped before its readers: in a race the index wakes a question once too often, never too rarely.
  // One clock for when each question's fetch began and when each change was announced: a change wakes only the questions
  // fetched before it, which read the document as it was.
  private val ticks = new java.util.concurrent.atomic.AtomicLong()

  /** The change feed's position now: a question read from here ([[reading]]) is woken by every change announced after
   *  it -- one between a round's batched read of the store and the question's own reading too. */
  def position(): Long = ticks.get()

  /** `question` asked anew, read from the feed's position `at` ([[position]], taken as its fetch began; by default the
   *  read beginning now): what it read before is forgotten, a change announced after `at` wakes it, and every key its
   *  answer reads is named through the [[Reading]] returned. A question this index does not keep reads into nothing. */
  def reading(question: Question, at: Long = ticks.incrementAndGet()): Reading =
    if !keeps.keeps(question) then ObservationReads.Ignored
    else {
      forget(question)
      keysOf.put(question, new Asked(at, Set.empty))
      key => read(question, key)
    }

  /** [[reading]] of a search, or of a film's record: the questions a store names by what they ask. */
  def readingSearch(query: CandidateQuery, at: Long = ticks.incrementAndGet()): Reading = reading(Question.Candidate(query), at)
  def readingRecord(tmdbId: TmdbId, at: Long = ticks.incrementAndGet()): Reading            = reading(Question.FilmRecord(tmdbId), at)

  /** The store read `key` for `question`. Every store read of a model passes here, so it builds no closure or option of
   *  its own, and a key its question already read files nothing (`SearchFilingsSpec`'s heap budget): only a key new to
   *  the question is filed, its entries swapped by compute. */
  private def read(question: Question, key: String): Unit = {
    val asked = keysOf.get(question)
    if asked == null || !asked.reads(key) then filed(question, key)
  }

  // No closure per filing: each holder's set swapped by compare-and-set, the maps' entries made by shared functions. A
  // key's holder dropped once empty (forget) may have just been filed into: filed again into the one now in the map.
  private def filed(question: Question, key: String): Unit = {
    val held = filedInto(question, key)
    // The question's entry is the one computeIfAbsent returns, never a get after a put: a forget (the question asked anew on
    // another thread) between the two left null. A forget after it leaves this filing in a detached entry: filed again into
    // the one now in the map, so the filing wins -- the question is being asked here now, its keys are tracked.
    askedOf(question, held.key)
  }

  @scala.annotation.tailrec private def filedInto(question: Question, key: String): Readers = {
    val held = readers.computeIfAbsent(key, ObservationReads.NewReaders)
    held.add(question)
    if readers.get(key) eq held then held else filedInto(question, key)
  }

  @scala.annotation.tailrec private def askedOf(question: Question, key: String): Unit = {
    val asked = keysOf.computeIfAbsent(question, ObservationReads.NewAsked)
    asked.add(key)
    if keysOf.get(question) ne asked then askedOf(question, key)
  }

  /** Drop what `question` read: it is being asked anew. */
  def forget(question: Question): Unit =
    Option(keysOf.remove(question)).foreach(_.keys.foreach { key =>
      Option(readers.get(key)).foreach { held => held.remove(question); readers.computeIfPresent(key, ObservationReads.DropEmpty) }
    })

  /** New content was filed (under the key the caller pairs it with), now: its position on the change feed. Its content
   *  is in place before it is announced, so a read beginning at or after the position reads it. Two changes of one key
   *  merge to the later position: a read between them read what the later replaced. */
  def changed(): Long = ticks.incrementAndGet()

  /** The readers of `key` now. */
  private def readersOf(key: String): Set[Question] = Option(readers.get(key)).fold(Set.empty[Question])(_.questions)

  /** The questions whose answers new content under `keys` can change: every question that reads one. */
  def changedBy(keys: Iterable[String]): AnswersChanged = answersOf(keys.flatMap(readersOf).toSet)

  /** The questions whose answers each change (a key, and its position: [[changed]]) can have changed: every question
   *  that read its key, unless its read began at or after the change -- it read that version. Who filed the change
   *  excuses no one: a question's own live ask filed what it read only if it read it back after (the batch adapter's
   *  read-back, `StoredFirstLookups.fetch`); a filing after that read-back (a slow ask, a retry) wakes it. And a question
   *  the model `holdsOpen` (holds unanswered: [[IncrementalResolver.holdsOpen]]) is woken whatever its position: the
   *  model holds a question's answer in more than one place -- a family's resolve asks a film's record for itself
   *  (`CandidateGeneration.records`) while the corpus holds the record it read before -- and the index one position a
   *  question, its latest read's, which the corpus's unanswered copy never read (Main #2712, #2716, #2717, #3325: the 2013
   *  "Catching Fire" left on Sunrise on the Reaping after a TMDB outage). */
  def changedBy(changes: Map[String, Long], holdsOpen: Question => Boolean = _ => false): AnswersChanged =
    answersOf(changes.toSeq.flatMap { case (key, at) =>
      readersOf(key).filter(question => holdsOpen(question) || !Option(keysOf.get(question)).exists(_.at >= at))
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
    import scala.jdk.CollectionConverters.*
    val held = java.util.Collections.newSetFromMap(new java.util.IdentityHashMap[String, java.lang.Boolean]())
    readers.keySet.asScala.foreach(held.add); keysOf.values.asScala.foreach(_.keys.foreach(held.add))
    held.size
  }

  /** Every key some question reads now — what the store's sweep must keep (`TmdbStoreSweep`). */
  def trackedKeys: Set[String] = { import scala.jdk.CollectionConverters.*; readers.keySet.asScala.toSet }
}

object ObservationReads {
  /** The questions reading one key, under the one string of the key every question's [[Asked]] names: an immutable value,
   *  replaced whole. */
  private[identity] final class Readers(val key: String) {
    private val held = new java.util.concurrent.atomic.AtomicReference[Set[Question]](Set.empty)
    def questions: Set[Question] = held.get
    def add(question: Question): Unit = { held.updateAndGet(was => if was(question) then was else was + question); () }
    def remove(question: Question): Unit = { held.updateAndGet(was => if was(question) then was - question else was); () }
  }
  private val NewReaders: java.util.function.Function[String, Readers] = key => new Readers(key)
  /** A key's holder dropped once no question reads it. */
  private val DropEmpty: java.util.function.BiFunction[String, Readers, Readers] = (_, held) => if held.questions.isEmpty then null else held

  private val NewAsked: java.util.function.Function[Question, Asked] = _ => new Asked(0L, Set.empty)

  /** When a question began asking, and the keys it read: a set swapped by compare-and-set. */
  private[identity] final class Asked(val at: Long, initial: Set[String]) {
    private val held = new java.util.concurrent.atomic.AtomicReference[Set[String]](initial)
    def keys: Set[String] = held.get
    def reads(key: String): Boolean = held.get.contains(key)
    def add(key: String): Unit = { held.updateAndGet(was => if was(key) then was else was + key); () }
  }

  /** One question's reading ([[ObservationReads.reading]]): names each store key its answer reads. */
  type Reading = String => Unit
  /** A reading nobody keeps: of a question its index does not track. */
  val Ignored: Reading = _ => ()

  /** Which questions an index keeps. */
  enum Keeps derives CanEqual {
    case Every, Searches, Nothing
    def keeps(question: Question): Boolean = this match {
      case Every    => true
      case Searches => question match { case Question.Candidate(_) => true; case _ => false }
      case Nothing  => false
    }
  }

  /** An index of the searches alone (`agreement.SearchFilings`): a record or a page read under it names nothing. */
  def ofSearches(): ObservationReads = new ObservationReads(new java.util.concurrent.ConcurrentHashMap[Question, Asked](), Keeps.Searches)

  /** Reads nothing: a reader nobody tracks -- nor any question it asks, whose keys would be held for no one. */
  val Untracked: ObservationReads = new ObservationReads(new java.util.concurrent.ConcurrentHashMap[Question, Asked](), Keeps.Nothing)
}
