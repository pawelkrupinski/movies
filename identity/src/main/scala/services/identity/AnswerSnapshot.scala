package services.identity

import models.ListingKey
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, Question}

/**
 * The answers one decision reads, as a value (docs/design/resolver-answer-snapshot.md): every search, film record and
 * venue page a resolve's question rounds fetched, each as the [[AnswerSource]] answered it once. A decision reads only
 * this, never the lookups, so it cannot read two versions of one answer, and a read outside it is MISSING -- a question
 * the rounds did not gather (`None` from a read), distinct from [[Answer.Unknown]], asked and not answered yet.
 *
 * Pages are held by the page they read (a venue and its page path, as one listing of several naming one page asks it
 * once), and whether a listing's venue publishes one by the listing.
 */
final case class AnswerSnapshot(searches: Map[CandidateQuery, Answer[Seq[Hit]]],
                                records: Map[Int, Answer[Option[Film]]],
                                pages: Map[AnswerSnapshot.Page, Answer[Option[DetailFacts]]],
                                detailed: Map[ListingKey, Boolean]) {
  def search(query: CandidateQuery): Option[Answer[Seq[Hit]]] = searches.get(query)
  def record(id: Int): Option[Answer[Option[Film]]]           = records.get(id)
  /** Whether `listing`'s venue publishes a page the source answers for, when the rounds asked. */
  def hasDetail(listing: Listing): Option[Boolean] = detailed.get(listing.key)
  /** `listing`'s page: `Some(None)` where its venue publishes none, `None` where the rounds never asked. */
  def page(listing: Listing): Option[Option[Answer[Option[DetailFacts]]]] =
    hasDetail(listing).flatMap(has => if (has) pages.get(AnswerSnapshot.Page.of(listing)).map(Some(_)) else Some(None))
  /** Both snapshots' answers; a question both hold keeps `later`'s (a later round's fetch of it). */
  def ++(later: AnswerSnapshot): AnswerSnapshot =
    AnswerSnapshot(searches ++ later.searches, records ++ later.records, pages ++ later.pages, detailed ++ later.detailed)
}

object AnswerSnapshot {
  /** The page a listing's detail reads: its venue and its page path. */
  final case class Page(venue: String, path: String)
  object Page {
    def of(listing: Listing): Page = Page(listing.venue, listing.page.getOrElse(""))
  }
  val Empty: AnswerSnapshot = AnswerSnapshot(Map.empty, Map.empty, Map.empty, Map.empty)

  /** A read of a question the rounds did not gather: no answer, not even [[Answer.Unknown]], can stand for it -- the
   *  rounds and the reads that follow them disagree, which is a fault of the code, never of the answers. */
  final case class Missing(question: Question)
    extends IllegalStateException(s"$question was read outside the answers its rounds gathered (docs/design/resolver-answer-snapshot.md)")
}

/**
 * Where a resolve's answers come from: one call answering a round of questions at once (the fetch step of
 * compute-then-commit). An implementation does the batching, the parallelism and the live asks; the decision that reads
 * the [[AnswerSnapshot]] it returns does none of them.
 */
trait AnswerSource {
  def fetch(questions: AnswerSource.Questions): AnswerSnapshot
  /** A round of `listings`' venue pages: each listing's detail facts, none where its venue publishes no page or it is
   *  not answered. */
  def detailsOf(listings: Seq[Listing]): Map[ListingKey, Option[DetailFacts]] = {
    val read = fetch(AnswerSource.Questions(pages = listings))
    listings.map(listing => listing.key -> read.page(listing).flatten.flatMap(_.answered.flatten)).toMap
  }
  /** A round of searches. */
  def searchesOf(queries: Seq[CandidateQuery]): Map[CandidateQuery, Answer[Seq[Hit]]] = fetch(AnswerSource.Questions(searches = queries)).searches
  /** A round of film records. */
  def recordsOf(ids: Seq[Int]): Map[Int, Answer[Option[Film]]] = fetch(AnswerSource.Questions(records = ids)).records
  /** Does the source number its films by their TMDB ids ([[IdentityLookups.numbersFilmsByTmdbId]])? */
  def numbersFilmsByTmdbId: Boolean
}

object AnswerSource {
  /** One round's questions: listings whose venue pages to read (and whether their venues publish one), searches and
   *  film records. Each is asked in the order given. */
  final case class Questions(pages: Seq[Listing] = Nil, searches: Seq[CandidateQuery] = Nil, records: Seq[Int] = Nil) {
    def isEmpty: Boolean = pages.isEmpty && searches.isEmpty && records.isEmpty
  }
}
