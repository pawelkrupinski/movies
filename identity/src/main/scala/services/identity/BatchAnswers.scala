package services.identity

import models.TmdbId
import java.util.concurrent.{CompletableFuture, CompletionException, ConcurrentHashMap}

import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, Question}

/**
 * One model batch's answers (docs/design/resolver-answer-snapshot.md, stage 2): every question asked of `inner` while
 * the batch runs is asked ONCE, and every reader of the batch -- the corpus context's refresh, each region resolved in
 * it, on any thread -- reads that one answer. So the context and a region can no longer hold two versions of one answer
 * (Main #2712, #2716, #2717: a region asked a record for itself after the context had read it, and a filing landed in
 * between). An answer filed meanwhile reaches the model as an event, which the next batch -- a new `BatchAnswers` --
 * reads afresh. Made per batch and dropped with it: nothing it holds outlives the batch.
 *
 * A question asked while another thread asks it waits for that ask's answer; one asked again within its own ask (on
 * the same thread) is asked again. A failed ask holds nothing: the next reader asks again. A question [[released]]
 * (no listing held asks it any more) is forgotten here too, so a later reader asks, and its reads are filed, anew.
 */
final class BatchAnswers private (inner: IdentityLookups, held: ConcurrentHashMap[Question, BatchAnswers.Asking])
    extends ForwardingIdentityLookups(inner) {
  def this(inner: IdentityLookups) = this(inner, new ConcurrentHashMap[Question, BatchAnswers.Asking]())

  /** One resolve of the batch: read through `inner`'s resolve ([[IdentityLookups.inResolve]]), its answers the batch's. */
  override def inResolve[A](body: IdentityLookups => A): A = inner.inResolve(resolving => body(new BatchAnswers(resolving, held)))

  /** `question`'s one answer this batch: held, being asked by another thread (waited for), or asked now by `ask`. */
  private def once[A](question: Question)(ask: => Answer[A]): Answer[A] = {
    val mine  = new BatchAnswers.Asking(Thread.currentThread)
    val prior = held.putIfAbsent(question, mine)
    Option(prior) match {
      case None => asked(question, mine)(ask)
      case Some(other) =>
        if (other.asker eq Thread.currentThread) && !other.answer.isDone then ask
        else BatchAnswers.joined(other)
    }
  }

  private def asked[A](question: Question, mine: BatchAnswers.Asking)(ask: => Answer[A]): Answer[A] =
    tools.AnyThrowable.rethrownAfter {
      val answer = ask
      mine.answer.complete(answer)
      answer
    } { e => held.remove(question, mine); mine.answer.completeExceptionally(e): Unit }

  override def detail(listing: Listing): Answer[Option[DetailFacts]] = once(Question.VenuePage(listing.key))(inner.detail(listing))
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]]  = once(Question.Candidate(query))(inner.candidates(query))
  override def film(tmdbId: TmdbId): Answer[Option[Film]]              = once(Question.FilmRecord(tmdbId))(inner.film(tmdbId))

  /** The round's questions this batch holds no answer to fetched from `inner` together (its batching and parallelism),
   *  every other one read from what the batch holds: one snapshot of the batch's answers. */
  override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
    val claimed = new BatchAnswers.Claims(held, Thread.currentThread)
    val fresh   = AnswerSource.Questions(
      questions.pages.filter(listing => claimed(Question.VenuePage(listing.key))),
      questions.searches.filter(query => claimed(Question.Candidate(query))),
      questions.records.filter(id => claimed(Question.FilmRecord(id))))
    tools.AnyThrowable.rethrownAfter(claimed.completed(if fresh.isEmpty then AnswerSnapshot.Empty else inner.fetch(fresh), fresh))(claimed.failed)
    IdentityLookups.fetched(questions, inner, IdentityLookups.Held)(detail, candidates, film)
  }

  override def released(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[models.ListingKey]): Unit = {
    queries.foreach(query => held.remove(Question.Candidate(query)))
    films.foreach(id => held.remove(Question.FilmRecord(id)))
    details.foreach(key => held.remove(Question.VenuePage(key)))
    inner.released(queries, films, details)
  }
}

private object BatchAnswers {
  /** A question being asked, by `asker`: its answer once asked. */
  final class Asking(val asker: Thread) { val answer = new CompletableFuture[Answer[?]]() }

  def joined[A](asking: Asking): Answer[A] =
    try asking.answer.join().asInstanceOf[Answer[A]]
    catch { case e: CompletionException => throw Option(e.getCause).getOrElse(e) }

  /** The questions one fetch claimed: the ones no reader of the batch held or was asking, now its to answer. */
  final class Claims(held: ConcurrentHashMap[Question, Asking], thread: Thread) {
    private val mine = scala.collection.mutable.LinkedHashMap.empty[Question, Asking]
    def apply(question: Question): Boolean = {
      val asking = new Asking(thread)
      val claimed = Option(held.putIfAbsent(question, asking)).isEmpty
      if claimed then mine(question) = asking
      claimed
    }
    /** Every claimed question answered from `fetched`. */
    def completed(fetched: AnswerSnapshot, fresh: AnswerSource.Questions): Unit = {
      fresh.pages.foreach(listing => complete(Question.VenuePage(listing.key),
        fetched.page(listing).map(_.getOrElse(Answer.Known(None))).getOrElse(Answer.Unknown)))
      fresh.searches.foreach(query => complete(Question.Candidate(query), fetched.searches(query)))
      fresh.records.foreach(id => complete(Question.FilmRecord(id), fetched.records(id)))
    }
    private def complete(question: Question, answer: Answer[?]): Unit = mine.get(question).foreach(_.answer.complete(answer))
    /** The fetch failed: nothing claimed and not answered is held, and every reader waiting on one is told. */
    def failed(e: Throwable): Unit = mine.foreach { case (question, asking) =>
      if asking.answer.completeExceptionally(e) then { val _ = held.remove(question, asking) }
    }
  }
}
