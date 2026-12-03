package services.readmodel

import java.util.concurrent.TimeUnit

import models.ResolvedMovie
import play.api.Logging
import settings.ShareCardFirstHold
import tools.concurrent.AtomicState

/**
 * THE FIRST-PUBLISH GATE, and the projector's one face of the share-card store ([[ShareCardLedger]]).
 *
 * A link-preview scraper caches `og:image` for about a month on its first fetch, so a card must not
 * go public before its share card exists — but no film waits longer than `firstCardHold` for one.
 * The gate keeps, per card not yet served, its source row and the instant its hold ends ([[HeldCard]]),
 * and the cards published by an expired hold that still have no share card (`shareCardPending` on
 * their documents, seeded from them at boot, so a later projection keeps the mark until the card
 * lands).
 *
 * What the gate does NOT decide is whether a card is served — that is the projector's memo of what it
 * wrote — nor when to re-project a row: it answers which rows' holds ran out ([[expiredRows]]), and the
 * projector projects them. Its holds and pending marks are one immutable value swapped atomically ([[ShareCardGate.GateState]]); the projector calls it on its writer.
 */
final class ShareCardGate(ledger: ShareCardLedger, firstCardHold: ShareCardFirstHold) extends Logging {

  import ShareCardGate.{Admission, GateState}

  // The gate's holds and pending marks as one immutable value, changed only by [[GateState]]'s pure steps.
  private val state = new AtomicState(GateState.empty)

  /** Whether any card is held. */
  def holdsAny: Boolean = state.get.held.nonEmpty

  /** Whether `card` is held. */
  def holds(card: String): Boolean = state.get.held.contains(card)

  /** The cards the gate is holding. */
  def heldCards: Set[String] = state.get.held.keySet

  /** The source row behind held card `card`. */
  def heldRow(card: String): Option[String] = state.get.held.get(card).map(_.row)

  /** The document to write for `projected` — its share card filled in — or None while the gate
   *  holds it back.
   *
   *  Only a card that is about to be SERVED for the first time — it has screenings, and the read model
   *  does not hold it `served` — is gated: a card whose inputs merely CHANGE keeps its current share
   *  card until the new one exists, which [[ShareCardLedger.current]] already answers. That covers a
   *  film coming BACK on screen: its document outlived its screenings (and the daily prune its card),
   *  and nothing about the document changes when they return. A held card is asked for its share card
   *  on every projection, and published with `shareCardPending` once its hold has run out. */
  def admit(rowId: String, projected: ResolvedMovie, screened: Boolean, served: Boolean, now: Long): Option[ResolvedMovie] = {
    val id        = projected._id
    val firstOne  = ShareCardGate.firstOne(screened, served, ledger.readyToPublish(projected)) // read before the swap, which may retry
    val admission = state.modify(GateState.admit(_, id, rowId, firstOne, now, firstCardHold.value.toMillis))
    admission match {
      case Admission.Hold(card)       => ledger.requestFirstCard(projected, java.time.Instant.ofEpochMilli(card.until)); None
      case Admission.Publish(expired) => warnWhenExpired(id, expired); Some(withShareCard(projected))
    }
  }

  private def warnWhenExpired(id: String, expired: Boolean): Unit =
    if (expired) logger.warn(s"share card: published $id without its card — none was ready within ${firstCardHold.value.toSeconds}s.")

  /** `projected` as the read model serves it: its current share card filled in. A card published
   *  pending (see [[admit]]) whose share card has landed since stops being pending, and the ledger
   *  hears of it. */
  def withShareCard(projected: ResolvedMovie): ResolvedMovie = {
    val id        = projected._id
    val shareCard = ledger.current(projected)
    val landed    = state.modify(GateState.landed(_, id, shareCard.nonEmpty))
    if (landed.nowLanded) ledger.onPendingCardLanded(id)
    projected.copy(shareCard = shareCard, shareCardPending = landed.stillPending)
  }

  /** Forget the holds on `rowId`'s cards that its projection no longer produces — it lost its
   *  readiness, or its display title moved to another card. Only [[admit]] releases a hold on a card
   *  still produced; a hold nothing produces was otherwise never released, and once expired it cost a
   *  read and a full re-projection of its row on every change event. */
  def dropHoldsNotProducedBy(rowId: String, produced: Set[String]): Unit =
    state.modify(current => (current.withoutHoldsOf(rowId, produced), ()))

  /** End the hold on `card` at `now` — its share card can't be made — returning its row to project. */
  def expireNow(card: String, now: Long): Option[String] =
    state.modify(_.expiredAt(card, now))

  /** The rows of every hold that has run out by `now`. */
  def expiredRows(now: Long): Set[String] =
    state.get.expiredRows(now)

  /** A card the read model already serves as published pending (`shareCardPending`), read at boot. */
  def seedPending(card: String): Unit = state.modify(current => (current.withPending(card), ()))

  /** `card` left the read model: no hold, no pending mark. */
  def forget(card: String): Unit = state.modify(current => (current.without(card), ()))

  /** A card was written to the read model — where a change to its inputs turns into a render. */
  def cardWritten(movie: ResolvedMovie, screened: Boolean): Unit = ledger.onProjected(movie, screened = screened)

  /** A card was retired from the read model: its share-card files go. */
  def cardRetired(card: String): Unit = ledger.onRetired(card)
}

object ShareCardGate {
  /** What the gate does with a card asked for. */
  private[readmodel] enum Admission {
    /** Held back (its hold, new or running) while its first share card is requested. */
    case Hold(card: HeldCard)
    /** Served now; `expired` when its hold ran out before a card came (published pending). */
    case Publish(expired: Boolean)
  }

  /** The held cards and the cards published pending: the gate's whole state, changed by pure steps. */
  private[readmodel] final case class GateState(held: Map[String, HeldCard], pending: Set[String]) {
    def withoutHoldsOf(rowId: String, produced: Set[String]): GateState =
      copy(held = held.filter { case (card, hold) => hold.row != rowId || produced(card) })
    def expiredAt(card: String, now: Long): (GateState, Option[String]) =
      held.get(card).fold((this, Option.empty[String]))(hold => (copy(held = held.updated(card, hold.copy(until = now))), Some(hold.row)))
    def expiredRows(now: Long): Set[String] = held.valuesIterator.filter(_.until <= now).map(_.row).toSet
    def withPending(card: String): GateState = copy(pending = pending + card)
    def without(card: String): GateState = copy(held = held - card, pending = pending - card)
  }

  /** What `withShareCard` learns: the card's pending mark after, and whether the share card landing just cleared it. */
  private[readmodel] final case class Landing(stillPending: Boolean, nowLanded: Boolean)

  private[readmodel] object GateState {
    val empty: GateState = GateState(Map.empty, Set.empty)

    /** `state` after the decision for card `id` (see [[admission]]), and that decision. */
    def admit(state: GateState, id: String, rowId: String, firstOne: Boolean, now: Long, holdMillis: Long): (GateState, Admission) = {
      val decision = admission(firstOne, state.held.get(id), rowId, now, holdMillis)
      decision match {
        case Admission.Hold(card)       => (state.copy(held = state.held.updated(id, card)), decision)
        case Admission.Publish(expired) => (state.copy(held = state.held - id, pending = if (expired) state.pending + id else state.pending), decision)
      }
    }

    /** A card's pending mark once its share card is (`present`) or is not there: a pending card whose share card has landed is cleared. */
    def landed(state: GateState, id: String, present: Boolean): (GateState, Landing) = {
      val pending = state.pending(id)
      if (present && pending) (state.copy(pending = state.pending - id), Landing(stillPending = false, nowLanded = true))
      else (state, Landing(stillPending = pending, nowLanded = false))
    }
  }

  /** Whether a card is to be served for the first time and has no share card yet. */
  private[readmodel] def firstOne(screened: Boolean, served: Boolean, ready: => Boolean): Boolean = screened && !served && !ready

  /** The decision for one card: a first-served card (`firstOne`) is held from `now` for `holdMillis`, keeping a hold
   *  it already has, and published once that hold has run out; any other card is published. */
  private[readmodel] def admission(firstOne: Boolean, current: Option[HeldCard], rowId: String, now: Long, holdMillis: Long): Admission =
    if (!firstOne) Admission.Publish(expired = false)
    else {
      val card = current.getOrElse(HeldCard(rowId, now + holdMillis))
      if (card.until <= now) Admission.Publish(expired = true) else Admission.Hold(card)
    }

  /** Two minutes: a render is a poster fetch (up to ~35s against a slow cinema origin) plus a
   *  composite, so this covers a cold one with room to spare while keeping a new film's first
   *  appearance close to its scrape. */
  val DefaultFirstCardHold: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.Duration(120L, TimeUnit.SECONDS)

  /** No share cards: every card is ready to publish, so nothing is ever held. */
  def ungated: ShareCardGate = new ShareCardGate(ShareCardLedger.none, ShareCardFirstHold(DefaultFirstCardHold))
}

/** A card held back by the first-publish gate: the source row that projects it, and when its
 *  hold ends (epoch millis). */
private[readmodel] final case class HeldCard(row: String, until: Long)
