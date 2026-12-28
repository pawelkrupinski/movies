package services.identity

import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters.*

import models.TmdbId
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, AnswersChanged, CandidateQuery, DetailFacts, Hit, ObservationReads, Question}

/** Listings with no venue detail page: a source answering TMDB's questions alone. */
trait PagelessLookups extends IdentityLookups {
  def hasDetail(listing: Listing): Boolean                  = false
  def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
}

/** A source that has asked everything and found no film anywhere: no venue detail page, every
 *  TMDB search empty and every film id unknown to TMDB. The model over it settles every listing
 *  unmatched, with nothing left to ask. */
object NoFilmLookups extends PagelessLookups {
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]      = Answer.Known(Nil)
  def film(tmdbId: TmdbId): Answer[Option[Film]] = Answer.Known(None)
}

/** Listings with no venue detail page whose TMDB questions are not answered yet: every search
 *  and film read is a gap — what a fill round asks before the store holds anything. */
object UnansweredTmdbLookups extends PagelessLookups {
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]      = Answer.Unknown
  def film(tmdbId: TmdbId): Answer[Option[Film]] = Answer.Unknown
}

/** A source that answers nothing yet: every page, search and film read a gap — an offline replay's live leg, which
 *  makes no request. */
object RefusingLookups extends IdentityLookups {
  def hasDetail(listing: Listing): Boolean                     = false
  def detail(listing: Listing): Answer[Option[DetailFacts]]    = Answer.Unknown
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]      = Answer.Unknown
  def film(tmdbId: TmdbId): Answer[Option[Film]] = Answer.Unknown
}

/** A source that knows exactly `answers`' searches, every other question a gap as [[RefusingLookups]]' are — a
 *  recording's live answers. `asked` counts the searches put to it. */
final class KnownSearchesLookups(answers: Map[CandidateQuery, Seq[Hit]]) extends ForwardingIdentityLookups(RefusingLookups) {
  val asked = new java.util.concurrent.atomic.AtomicInteger
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = {
    asked.incrementAndGet()
    answers.get(query).fold[Answer[Seq[Hit]]](Answer.Unknown)(Answer.Known(_))
  }
}

/**
 * `inner`'s answers but the venue pages, searches and film records `held` names, each `Unknown` until [[release]]d:
 * what a fill has not filed yet. Each held question asked is noted ([[awaiting]]), as the worker's fill notes a gap and
 * files its answer later. A record's release day, cast and overview are never held.
 */
open class WithheldLookups(inner: IdentityLookups, held: Question => Boolean) extends InterceptedLookups(inner) {
  private val released = ConcurrentHashMap.newKeySet[Question]()
  private val asked    = ConcurrentHashMap.newKeySet[Question]()

  protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] =
    WithheldLookups.questionOf(read).filter(question => !released.contains(question) && held(question)) match {
      case Some(question) => asked.add(question); Answer.Unknown
      case None           => ask
    }

  /** The held questions asked and not released yet. */
  def awaiting: Seq[Question] = asked.asScala.toSeq
  def pending: Boolean = !asked.isEmpty

  /** `questions` answered from now on, as a filing of them: the change it makes. */
  def release(questions: Iterable[Question]): AnswersChanged = {
    questions.foreach { question => asked.remove(question); released.add(question) }
    AnswersChanged(questions.collect { case Question.Candidate(query) => query }.toSet,
      questions.collect { case Question.FilmRecord(film) => film }.toSet,
      questions.collect { case Question.VenuePage(key) => key }.toSet)
  }

  /** Every held question asked so far released. */
  def releaseAll(): AnswersChanged = release(awaiting)
}

object WithheldLookups {
  /** `inner`'s answers but the venue pages, searches and film records `held` names when asked, each `Unknown`: no note
   *  kept, nothing released -- `held` itself says when one is filed. */
  def withholding(inner: IdentityLookups)(held: Question => Boolean): IdentityLookups = new InterceptedLookups(inner) {
    protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] = if questionOf(read).exists(held) then Answer.Unknown else ask
  }

  /** The question a read asks, when it is one a fill files: a venue page, a search or a film's record. */
  def questionOf(read: LookupRead[?]): Option[Question] = read match {
    case LookupRead.Page(listing) => Some(Question.VenuePage(listing.key))
    case LookupRead.Search(query) => Some(Question.Candidate(query))
    case LookupRead.Record(film)  => Some(Question.FilmRecord(film))
    case _                        => None
  }
}

/** `table`'s films, and venue pages over them: a listing's venue publishes a page where `detailed` says so, stating what
 *  `facts` holds of it (read afresh at each ask). */
final class PagedLookups(table: IdentityLookups, detailed: Listing => Boolean, facts: Listing => Option[DetailFacts])
    extends ForwardingIdentityLookups(table) {
  override def hasDetail(listing: Listing): Boolean                  = detailed(listing)
  override def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(facts(listing))
}

object PagedLookups {
  /** A page on exactly the listings `facts` states something of. */
  def stating(table: IdentityLookups)(facts: Listing => Option[DetailFacts]): PagedLookups =
    new PagedLookups(table, facts(_).isDefined, facts)

  /** A page on every listing, stating `facts` of it (none where it holds nothing). */
  def everywhere(table: IdentityLookups)(facts: Listing => Option[DetailFacts]): PagedLookups =
    new PagedLookups(table, _ => true, facts)

  /** A page on every listing naming one, each stating `page`. */
  def onEveryPage(table: IdentityLookups, page: DetailFacts): PagedLookups =
    stating(table)(_.page.map(_ => page))
}

/** `inner`, each search read into `reads` as a TMDB store's documents: the search's own (`queryKey`), then each hit's
 *  film (`filmKey`) -- as the worker's store lookups read them into the live stage's index (`StoredTmdbLookups`' readings),
 *  so a filing of either names the searches that read it ([[agreement.SearchFilings.searchesReading]]). */
final class SearchDocumentReads(inner: IdentityLookups, reads: ObservationReads, queryKey: CandidateQuery => String,
                                filmKey: TmdbId => String) extends ForwardingIdentityLookups(inner) {
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = {
    val reading = reads.reading(Question.Candidate(query))
    val answer  = inner.candidates(query)
    reading(queryKey(query))
    answer.answered.foreach(_.foreach(hit => reading(filmKey(hit.tmdbId))))
    answer
  }
}
