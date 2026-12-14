package services.identity

import models.TmdbId
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ProseWords}

/**
 * `inner`'s lookups, each of the six answers passed through ONE function, [[around]]: handed what is asked
 * ([[LookupRead]]) and the ask of `inner`, it may note the read, answer it otherwise, or ask. Every other question is
 * forwarded as asked ([[ForwardingIdentityLookups]]).
 */
abstract class InterceptedLookups(inner: IdentityLookups) extends ForwardingIdentityLookups(inner) {
  /** The answer to `read`: `ask` is `inner`'s. */
  protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A]

  override def detail(listing: Listing): Answer[Option[DetailFacts]] = around(LookupRead.Page(listing), inner.detail(listing))
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = around(LookupRead.Search(query), inner.candidates(query))
  override def film(tmdbId: TmdbId): Answer[Option[Film]]            = around(LookupRead.Record(tmdbId), inner.film(tmdbId))
  override def releaseDay(tmdbId: TmdbId): Answer[Option[java.time.LocalDate]] = around(LookupRead.Release(tmdbId), inner.releaseDay(tmdbId))
  override def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]]     = around(LookupRead.Cast(tmdbId), inner.cast(tmdbId))
  override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]]  = around(LookupRead.Overview(tmdbId), inner.overview(tmdbId))
}

object InterceptedLookups {
  /** `inner`, each read handed to `note` before it is asked. */
  def noting(inner: IdentityLookups)(note: LookupRead[?] => Unit): IdentityLookups = new InterceptedLookups(inner) {
    protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] = { note(read); ask }
  }
}
