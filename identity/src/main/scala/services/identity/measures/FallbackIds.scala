package services.identity.measures

import models.{ImdbId, TmdbId}
import services.identity.vocabulary.Answer

/**
 * Candidate ids of films no TMDB record holds, found in a FALLBACK SOURCE — a film database the resolver turns to only
 * once TMDB's candidates gave it no film (an [[CandidateQuery.ImdbTitled]] answer carries them). The resolver keys every candidate by an Int, a
 * TMDB id; a fallback film takes a NEGATIVE one, its source in the high bits and its own number in the low, so the two
 * never meet and a decision's TMDB `film` is never one ([[ResolverDecision.fallback]] carries it instead).
 */
object FallbackIds {

  /** A fallback source, by the code its ids carry and the name a decision stores. */
  enum Source(val code: Int, val label: String) {
    /** IMDb: a title's number (tt0064570 → 64570). */
    case Imdb extends Source(1, "imdb")
  }

  /** The bits a source's own number may take: IMDb's numbers run to tens of millions. */
  private val NumberBits = 27
  private val NumberMask = (1 << NumberBits) - 1

  /** The candidate id of `source`'s film `number`; `None` for a number the id space cannot hold. */
  def of(source: Source, number: Int): Option[TmdbId] =
    Option.when(number > 0 && number <= NumberMask)(TmdbId(-((source.code << NumberBits) | number)))

  /** Is `id` a fallback source's film, not a TMDB one? */
  def isFallback(id: TmdbId): Boolean = id.value < 0

  /** What only TMDB's record of a film holds (its cast, its overview), as `read` answers it: none for a fallback
   *  source's film, which keeps none. */
  def tmdbOnly[A](id: TmdbId)(read: => Answer[Option[A]]): Answer[Option[A]] =
    if (isFallback(id)) Answer.Known(None) else read

  /** The source and number a fallback id names. */
  def unapply(id: TmdbId): Option[(Source, Int)] =
    Option.when(isFallback(id)) { val bits = -id.value; (bits >>> NumberBits, bits & NumberMask) }
      .flatMap { case (code, number) => Source.values.find(_.code == code).map(_ -> number) }

  /** The IMDb id an IMDb fallback id names ("tt0064570"). */
  def imdbId(id: TmdbId): Option[ImdbId] = unapply(id).collect { case (Source.Imdb, number) => number }.flatMap(IdentityMeasures.imdbId)

  /** The fallback id of an IMDb id; `None` for anything else. */
  def ofImdbId(imdbId: ImdbId): Option[TmdbId] =
    of(Source.Imdb, IdentityMeasures.imdbNumber(imdbId))
}
