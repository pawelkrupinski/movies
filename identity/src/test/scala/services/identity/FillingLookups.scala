package services.identity

import models.TmdbId
import services.identity.measures.{Film, Listing, Resolution}
import scala.collection.mutable
import scala.util.Random
import services.identity.vocabulary.{Answer, AnswersChanged, CandidateQuery, DetailFacts, Hit}

/** `inner` with some questions not answered yet — a question is a gap the first time it is seen with
 *  probability 0.3 — and `answer` closing about half of the open ones, as a fill round does. */
final class FillingLookups(inner: IdentityLookups, rnd: Random) extends IdentityLookups {
  private val openQueries = mutable.HashSet.empty[CandidateQuery]
  private val openFilms   = mutable.HashSet.empty[TmdbId]
  private val seenQueries = mutable.HashSet.empty[CandidateQuery]
  private val seenFilms   = mutable.HashSet.empty[TmdbId]
  // A question is a gap the first time it is seen with probability 0.3, and stays one until answered.
  private def gapQuery(q: CandidateQuery) = { if (seenQueries.add(q) && rnd.nextDouble() < 0.3) openQueries += q; openQueries(q) }
  private def gapFilm(id: TmdbId)         = { if (seenFilms.add(id) && rnd.nextDouble() < 0.3) openFilms += id; openFilms(id) }
  def hasDetail(l: Listing): Boolean = inner.hasDetail(l)
  def detail(l: Listing): Answer[Option[DetailFacts]] = inner.detail(l)
  def candidates(q: CandidateQuery): Answer[Seq[Hit]] =
    if (gapQuery(q)) Answer.Unknown else { val answer = inner.candidates(q); answer.answered.foreach(named ++= _.map(_.tmdbId)); answer }
  private val named = mutable.HashSet.empty[TmdbId]
  /** Every film an answer has named: every film a context could hold a candidate of. */
  def namedFilms: Set[TmdbId] = named.toSet
  def film(id: TmdbId): Answer[Option[Film]] = if (gapFilm(id)) Answer.Unknown else inner.film(id)
  /** Answer about half of the open questions — at least one while any is open, so that an empty answer means the fill
   *  ran dry and not that the coin chose none of the last few (which left them stale for a caller looping until empty:
   *  12 of 30 seeds of IncrementalResolverSpec's gaps case on 2026-10-03); what changed. */
  def answer(): AnswersChanged = {
    val drawn   = openQueries.toSeq.sorted.filter(_ => rnd.nextBoolean()).toSet
    val films0  = openFilms.toSeq.sorted.filter(_ => rnd.nextBoolean()).toSet
    val (queries, films) =
      if (drawn.isEmpty && films0.isEmpty) (openQueries.toSeq.sorted.take(1).toSet, if (openQueries.isEmpty) openFilms.toSeq.sorted.take(1).toSet else Set.empty[TmdbId])
      else (drawn, films0)
    openQueries --= queries; openFilms --= films
    AnswersChanged(queries, films)
  }
}

object FillingLookups {
  /** `inner` filling as the seeded random sequences of `seed` fill it: every property replaying a seed draws its gaps so. */
  def seeded(inner: IdentityLookups, seed: Long): FillingLookups = new FillingLookups(inner, new Random(seed * 31))
}

/** One event the identity model takes: listings a scrape saw, listings it no longer sees, answers filed. */
enum IdentityEvent {
  case Seen(listings: Seq[Listing])
  case Gone(keys: Seq[models.ListingKey])
  case Answered(changed: AnswersChanged)

  /** Hand the event to `model` as one batch of its own. */
  def applyTo(model: IncrementalResolver): Unit = this match {
    case Seen(listings) => model.batch(seen = listings)
    case Gone(keys)     => model.batch(gone = keys)
    case Answered(c)    => model.batch(answered = c)
  }

  def label: String = this match {
    case Seen(listings) => s"seen ${listings.size}"
    case Gone(keys)     => s"gone ${keys.size}"
    case Answered(c)    => s"answered ${c.queries.size}+${c.films.size}"
  }
}

/** A random sequence of `steps` events over `listings` — batches arriving, some leaving (to arrive
 *  again later), and the fill answering gaps — with `held`, the listings the model holds after each. */
final class RandomIdentityEvents(listings: Seq[Listing], lookups: FillingLookups, seed: Long, steps: Int = 40) {
  private val rnd     = new Random(seed)
  private val pending = mutable.Queue.from(rnd.shuffle(listings))
  val held = mutable.LinkedHashMap.empty[models.ListingKey, Listing]

  def events: Iterator[IdentityEvent] = Iterator.range(0, steps).map { _ =>
    rnd.nextInt(10) match {
      case 0 | 1 | 2 | 3 if pending.nonEmpty =>
        val batch = ArrivingListings.upToSix(pending, held, rnd)
        IdentityEvent.Seen(batch)
      case 4 | 5 if held.nonEmpty =>
        val gone = rnd.shuffle(held.keys.toSeq).take(1 + rnd.nextInt(3))
        pending ++= gone.flatMap(held.remove)
        IdentityEvent.Gone(gone)
      case _ => IdentityEvent.Answered(lookups.answer())
    }
  }

  /** The first event after which `model`, told every one, decides otherwise than `whole` does of the listings held then. */
  def firstDivergence(model: IncrementalResolver)(whole: Iterable[Listing] => Resolution): Option[String] =
    events.zipWithIndex.flatMap { case (event, step) =>
      event.applyTo(model)
      Option.when(ResolutionSignature.of(model) != ResolutionSignature.of(whole(held.values)))(s"seed $seed, step $step (${event.label})")
    }.nextOption()
}

/** A scrape's batch in a random history: one to six of the listings still `pending`, from then on `held`. */
object ArrivingListings {
  def upToSix(pending: mutable.Queue[Listing], held: mutable.Map[models.ListingKey, Listing], rnd: Random): Seq[Listing] = {
    val batch = Seq.fill(1 + rnd.nextInt(6))(()).flatMap(_ => Option.when(pending.nonEmpty)(pending.dequeue()))
    batch.foreach(listing => held(listing.key) = listing)
    batch
  }
}
