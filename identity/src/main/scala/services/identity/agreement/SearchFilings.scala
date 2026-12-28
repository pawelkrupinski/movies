package services.identity.agreement

import java.util.concurrent.ConcurrentLinkedQueue

import services.identity.vocabulary.{CandidateQuery, ObservationReads, Question}

/**
 * PER-SEARCH FILING IDS (docs/design/search-filing-ids.md): each TMDB search is filed under its own id
 * ([[services.identity.vocabulary.Dependency.searchId]]), so a filing re-reads only the kept receipts naming that search.
 * A store files DOCUMENTS, so this holds the stage's own index of which TMDB store documents each search read: the
 * stage's TMDB lookups read every search into it ([[ObservationReads.reading]], the searches alone: `ofSearches`), and a
 * document's filing names the searches it can move ([[searchesReading]]) -- its root, a hit's film, a person, a
 * suggestion's find, whatever lay below it when it was read.
 *
 * The index holds the searches a kept receipt or the last apply names, no more: a search the last receipt naming it
 * left, and no apply read since, is dropped at an apply's end ([[pruned]]); one a receipt names that the index never
 * saw asked -- every stored verdict at a boot, trusted unread -- is asked once through `prime` (the store's lookups,
 * tracked into `reads`) at the next apply's start ([[primed]]), so a document below it filed later finds it. What its
 * documents' filings were before the index knew it is unknown, so each such search is FILED then (`file`: a filing of
 * the search itself, published on the answers' feed as any document's is), and at the stage's first apply every search
 * a stored receipt names is: the process before this one filed what its last apply never read (prod, 2026-12-01/02:
 * six receipts a restart trusted read a search its predecessor had filed 7 to 103 s before it stopped).
 *
 * A route this index misses leaves a receipt standing on a search that moved: full validation reads kept verdicts again
 * whole and counts such a one as drift (`AgreementStage.validating`, the `IdentityAgreementValidationDrifted` alert).
 *
 * Concurrency: [[searchesReading]] from any thread (the filing thread); [[held]], [[released]] and [[unread]] queue
 * from the applying thread, [[primed]] and [[pruned]] drain there.
 */
final class SearchFilings(val reads: ObservationReads, prime: CandidateQuery => Unit, file: CandidateQuery => Unit) {
  /** Searches a receipt came to name since the last apply began: asked at its start unless already tracked. */
  private val toPrime   = new ConcurrentLinkedQueue[CandidateQuery]()
  /** Searches the last receipt naming them left, or the last apply's takes no longer read: dropped at the apply's end
   *  unless read again meanwhile. */
  private val toRelease = new ConcurrentLinkedQueue[CandidateQuery]()

  /** `changes`, carrying this index to the stage reading them ([[AnswerChanges.searchFilings]]). */
  def over(changes: AnswerChanges): AnswerChanges = new AnswerChanges {
    def changedSince(version: Long): Option[Set[String]] = changes.changedSince(version)
    override def searchFilings: Option[SearchFilings] = Some(SearchFilings.this)
  }

  /** The searches a filing of the TMDB store's document `key` can move: those that read it. */
  def searchesReading(key: String): Set[CandidateQuery] = reads.changedBy(Seq(key)).queries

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
  def primed(apply: AgreementStage.Apply): Unit = drained(toPrime) { query =>
    val unknown = !reads.tracks(Question.Candidate(query))
    if unknown then prime(query)
    if unknown || apply == AgreementStage.Apply.First then file(query)
  }

  /** An apply ends: each search released or no longer read, dropped from the index unless `stillRead`. */
  def pruned(stillRead: CandidateQuery => Boolean): Unit =
    drained(toRelease)(query => if !stillRead(query) then reads.forget(Question.Candidate(query)))

  private def drained(queue: ConcurrentLinkedQueue[CandidateQuery])(each: CandidateQuery => Unit): Unit = {
    Iterator.continually(Option(queue.poll())).takeWhile(_.isDefined).flatten.foreach(each)
  }
}
