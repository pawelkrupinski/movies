package services.readmodel

import models.{CardId, ResolvedMovie}

/**
 * What the read-model projection asks of the share-card store — the seam between the pure
 * projection (common) and the worker's rendered-card files (which only the worker can see).
 *
 * The projection writes `ResolvedMovie.shareCard` from [[current]], so the web learns a card's
 * path and version from `web_movies` and never touches the filesystem. [[onProjected]] is where a
 * change to a card's inputs turns into a render; [[readyToPublish]] and [[requestFirstCard]]
 * are the FIRST-PUBLISH GATE: a link-preview scraper (Facebook above all) fetches `og:image`
 * once and caches the answer for about a month, so a film that goes public before its card
 * exists keeps the fallback image wherever it was shared in that window. The projector holds a
 * brand-new card back (bounded, see [[ShareCardGate]]) until [[readyToPublish]] says yes.
 */
trait ShareCardLedger {

  /** `movie`'s card as its `web_movies` document should carry it — `<film>.jpg?v=<version>` of the
   *  film's one card file, the latest render (so the previous card while a new one renders), or
   *  none. */
  def current(movie: ResolvedMovie): Option[String]

  /** True when `movie` may go public now: every card it should have exists, or it will never
   *  have one (no share cards in this deployment). */
  def readyToPublish(movie: ResolvedMovie): Boolean

  /** Render `movie`'s cards ahead of everything else, then have the projection publish it —
   *  the first-publish gate's request, made on every projection while the card is held. `until`
   *  is when its hold ends: the projection must be asked again then (see
   *  [[ReadModelProjector.releaseExpiredHolds]]). Must not block. */
  def requestFirstCard(movie: ResolvedMovie, until: java.time.Instant): Unit

  /** A card published by an expired hold (`shareCardPending`) has its share card now — the
   *  preview scrapers that cached the fallback should be asked to look again. */
  def onPendingCardLanded(filmId: CardId): Unit

  /** The document of a card on screen was written with new content. */
  def onProjected(movie: ResolvedMovie): Unit

  /** The document of a card with no screenings was written: a film with none is not served, so it gets no card. */
  def onUnscreened(movie: ResolvedMovie): Unit

  /** A card left the read model (its row was deleted, merged away, or lost its readiness): its
   *  share-card files have nothing left to serve. */
  def onRetired(filmId: CardId): Unit
}

object ShareCardLedger {
  /** No share cards: nothing is current, nothing is ever held, nothing is rendered. What the
   *  projection runs with wherever the worker has no card directory (tests, fixtures, dev). */
  val none: ShareCardLedger = new ShareCardLedger {
    def current(movie: ResolvedMovie): Option[String]        = None
    def readyToPublish(movie: ResolvedMovie): Boolean        = true
    def requestFirstCard(movie: ResolvedMovie, until: java.time.Instant): Unit = ()
    def onPendingCardLanded(filmId: CardId): Unit            = ()
    def onProjected(movie: ResolvedMovie): Unit = ()
    def onUnscreened(movie: ResolvedMovie): Unit = ()
    def onRetired(filmId: CardId): Unit                      = ()
  }
}
