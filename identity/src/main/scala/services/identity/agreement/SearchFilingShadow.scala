package services.identity.agreement

import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue}

import services.identity.vocabulary.{CandidateQuery, Dependency, ObservationReads, Question}

/**
 * THE SHADOW OF PER-SEARCH FILING IDS (docs/design/search-filing-ids.md, stage 1): while every TMDB search is still filed
 * under the one id all share ([[Dependency.QueryFiled]]) and that id decides which kept receipts are read again, the
 * filings each search would get of its own are computed beside it, and every receipt the shared id's re-read found
 * MOVED is counted as reached by them or MISSED ([[moved]]). A week of no miss in every country is what lets the switch
 * (stage 2) decide by them.
 *
 * `reads` is the stage's own index of which TMDB store documents each search read (the stage's TMDB lookups ask every
 * search inside [[ObservationReads.asking]]: [[services.identity.AskedSearches]]), so a document's filing names the
 * searches it can move ([[searchesReading]]) — its root, a hit's film, a person, a suggestion's find, whatever lay below
 * it when it was read. The filing side ([[filed]], on the filing thread) notes when each was filed, by the stage's
 * answers' version; a kept receipt checked at a version before it would have been read again by it ([[reached]]).
 *
 * The index holds the searches a kept receipt or the last apply names, no more: a search the last receipt naming it
 * left, and no apply read since, is dropped at an apply's end ([[pruned]]); one a receipt names that the index never
 * saw asked — every stored verdict at a boot, trusted unread — is asked once through `prime` (the store's lookups,
 * tracked into `reads`) at the next apply's start ([[primed]]), so a document below it filed later finds it. What its
 * documents' filings were before the index knew it is unknown, so each such search is FILED then (`file`: a filing of
 * the search itself, published on the answers' feed as any document's is), and at the stage's first apply every search
 * a stored receipt names is: the process before this one filed what its last apply never read (prod, 2026-12-01/02:
 * six receipts a restart trusted read a search its predecessor had filed 7 to 103 s before it stopped).
 *
 * Concurrency: [[filed]] and [[reached]] from any thread (the filing thread and the applying one); [[held]],
 * [[released]], [[primed]], [[pruned]] and [[moved]] on the applying thread.
 */
final class SearchFilingShadow(val reads: ObservationReads, prime: CandidateQuery => Unit, file: CandidateQuery => Unit,
                               sink: SearchFilingShadow.Sink) {
  /** Each search's latest filing, as the first version of the stage's answers that holds it. */
  private val filedAt  = new ConcurrentHashMap[CandidateQuery, java.lang.Long]()
  /** Searches a receipt came to name since the last apply began: asked at its start unless already tracked. */
  private val toPrime  = new ConcurrentLinkedQueue[CandidateQuery]()
  /** Searches the last receipt naming them left, or the last apply's takes no longer read: dropped at the apply's end
   *  unless read again meanwhile. */
  private val toRelease = new ConcurrentLinkedQueue[CandidateQuery]()

  /** `changes`, carrying this shadow to the stage reading them ([[AnswerChanges.searchFilings]]). */
  def over(changes: AnswerChanges): AnswerChanges = new AnswerChanges {
    def changedSince(version: Long): Option[Set[String]] = changes.changedSince(version)
    override def searchFilings: Option[SearchFilingShadow] = Some(SearchFilingShadow.this)
  }

  /** The searches a filing of the TMDB store's document `key` can move: those that read it. */
  def searchesReading(key: String): Set[CandidateQuery] = reads.changedBy(Seq(key)).queries

  /** What a store's filing of a document tells this shadow (the family store's `searchFiledBy`): the searches
   *  `searchesOf` names for its key, read through this shadow's index ([[searchesReading]]), filed at the version before
   *  it, and handed back -- the store files them under the shared id too. */
  def filing(searchesOf: (String, String => Set[CandidateQuery]) => Set[CandidateQuery]): (String, Long) => Set[CandidateQuery] =
    (key, version) => { val searches = searchesOf(key, searchesReading); filed(searches, version); searches }

  /** `searches` filed with the stage's answers at `version` (before the filing counts in it): a receipt checked at an
   *  earlier version than the one after it has not read them. */
  def filed(searches: Iterable[CandidateQuery], version: Long): Unit =
    searches.foreach(query => filedAt.merge(query, version + 1, (a, b) => math.max(a, b)))

  /** Was `query` filed since a receipt checked at `at` read it? */
  def reached(query: CandidateQuery, at: Long): Boolean = { val filed = filedAt.get(query); filed != null && filed > at }

  /** A kept receipt came to name `query`, which none named before. */
  def held(query: CandidateQuery): Unit = { val _ = toPrime.add(query) }
  /** The last kept receipt naming `query` is gone. */
  def released(query: CandidateQuery): Unit = { val _ = toRelease.add(query) }
  /** The searches the last apply's takes read that this one's did not. */
  def unread(queries: Iterable[CandidateQuery]): Unit = queries.foreach(toRelease.add)

  /** An apply begins: every search a receipt came to name that the index never saw asked, asked once ([[prime]]) and
   *  filed ([[file]]): what its documents' filings were before the index knew them is unknown, so a receipt checked
   *  before is read again for it. On the stage's `first` apply every search a stored receipt names is filed, asked or
   *  not: the receipts are trusted as of the boot, and the process before filed what its last apply never read. */
  def primed(first: Boolean): Unit = drained(toPrime) { query =>
    val unknown = !reads.tracks(Question.Candidate(query))
    if (unknown) prime(query)
    if (unknown || first) file(query)
  }

  /** An apply ends: each search released or no longer read, dropped from the index unless `stillRead`. */
  def pruned(stillRead: CandidateQuery => Boolean): Unit =
    drained(toRelease)(query => if (!stillRead(query)) { reads.forget(Question.Candidate(query)); filedAt.remove(query) })

  /** `again` for the receipt `receipt` (`receiptReads`, checked at `at`; `filed`, the filings since): each read it finds
   *  moved told to [[moved]]. */
  def watching(receipt: String, at: Long, receiptReads: collection.Map[Dependency, Long], filed: => Option[Set[String]],
               again: (Dependency, Long) => Boolean): (Dependency, Long) => Boolean = {
    lazy val filedSince = filed
    (read, recorded) => again(read, recorded) || { moved(receipt, read, at, receiptReads, filedSince, again); false }
  }

  /** The receipt `receipt` (`receiptReads`, checked at `at`) was found moved by the shared id's re-read of `read`:
   *  counted as reached by the per-search filings, or MISSED — `read` a search none of them reached since `at`, and no
   *  other read of the receipt they reached (a search filed since, or anything else filed since: `filed`, the filings
   *  since `at`) moved (`again` false). A read not a search is no business of the shadow's. */
  def moved(receipt: String, read: Dependency, at: Long, receiptReads: collection.Map[Dependency, Long], filed: => Option[Set[String]],
            again: (Dependency, Long) => Boolean): Unit = read match {
    case Dependency.Lookup(_, _, Question.Candidate(query)) =>
      if (reached(query, at) || otherMoved(read, at, receiptReads, filed, again)) sink.reached() else sink.missed(receipt, query, at)
    case _ => ()
  }

  /** Did a read of the receipt besides `read` that the per-search filings reach since `at` move? */
  private def otherMoved(read: Dependency, at: Long, receiptReads: collection.Map[Dependency, Long], filed: => Option[Set[String]],
                         again: (Dependency, Long) => Boolean): Boolean = {
    lazy val filedSince = filed
    receiptReads.exists { case (other, digest) => other != read && reachedBy(other, at, filedSince) && !again(other, digest) }
  }

  /** Would the per-search filings since `at` read `read` again: a search filed since, or any other read filed since
   *  (`filedSince`; unknown counts as filed)? */
  private def reachedBy(read: Dependency, at: Long, filedSince: => Option[Set[String]]): Boolean = read match {
    case Dependency.Lookup(_, _, Question.Candidate(search)) => reached(search, at)
    case _                                                   => filedSince.forall(_(read.filing))
  }

  private def drained(queue: ConcurrentLinkedQueue[CandidateQuery])(each: CandidateQuery => Unit): Unit = {
    var next = queue.poll()
    while (next != null) { each(next); next = queue.poll() }
  }
}

object SearchFilingShadow {
  /** Where the shadow's counts go: the worker's counter (`kinowo_worker_identity_agreement_search_filings_total`), and a
   *  log line naming each miss's receipt and search, so a count above zero can be traced. */
  trait Sink {
    /** A moved receipt the per-search filings reached. */
    def reached(): Unit
    /** A moved receipt they did not: `receipt` read `query`, which no per-search filing reached since version `at`. */
    def missed(receipt: String, query: CandidateQuery, at: Long): Unit
  }
}
