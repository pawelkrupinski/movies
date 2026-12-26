package services.readmodel

import models.{CardId, ResolvedMovie}

import java.time.Instant

/** The share-card ledger as the projection sees it: which cards exist is set by the spec, and every call is kept. */
final class ScriptedShareCardLedger extends ShareCardLedger {
  var cards     = Map.empty[CardId, String]
  val requested = scala.collection.mutable.Buffer.empty[(CardId, Instant)]
  /** Each card written, screened or not (see [[unscreened]]). */
  val projected = scala.collection.mutable.Buffer.empty[CardId]
  /** The cards written with no screening. */
  val unscreened = scala.collection.mutable.Buffer.empty[CardId]
  val landed    = scala.collection.mutable.Buffer.empty[CardId]
  def current(movie: ResolvedMovie): Option[String]      = cards.get(movie._id)
  def readyToPublish(movie: ResolvedMovie): Boolean      = cards.contains(movie._id)
  def requestFirstCard(movie: ResolvedMovie, until: Instant): Unit = requested += (movie._id -> until)
  def onPendingCardLanded(filmId: CardId): Unit          = landed += filmId
  def onProjected(movie: ResolvedMovie): Unit = projected += movie._id
  def onUnscreened(movie: ResolvedMovie): Unit = { projected += movie._id; unscreened += movie._id }
  val retired = scala.collection.mutable.Buffer.empty[CardId]
  def onRetired(filmId: CardId): Unit                    = retired += filmId
}
