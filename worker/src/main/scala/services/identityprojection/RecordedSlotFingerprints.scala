package services.identityprojection

import java.util.concurrent.atomic.AtomicReference

import scala.util.Try

import services.identity.{VenueSlotFingerprints, VenueSlotMemo}

/** The venue slot fingerprints the store holds (`identity_slot_fingerprints`), as far as this worker knows: read once
 *  to [[seed]] the projection's slot memo after a boot, so a restarted worker reuses the slots the last run kept, and
 *  kept in step as each periodic projection [[record]]s what the memo then keeps. Logs under the projection's `logger`. */
final class RecordedSlotFingerprints(fingerprints: VenueSlotFingerprints, logger: play.api.Logger) {
  /** The fingerprints the store holds, as far as this worker knows: none read yet until the first projection. */
  private val recorded = new AtomicReference(Option.empty[Set[Long]])

  /** Seed `slotMemo`, before the first projection after a boot, with the slots the last run kept. */
  def seed(slotMemo: VenueSlotMemo): Unit = if recorded.get.isEmpty then {
    val stored = Try(fingerprints.all()).fold(e => { logger.warn("identity projection: reading the venue slot fingerprints failed; " +
      "the first projection builds every slot", e); Set.empty[Long] }, identity)
    slotMemo.seed(stored)
    recorded.set(Some(stored))
  }

  /** Record the fingerprints of the slots `slotMemo` now keeps, writing only those that moved. One that fails is
   *  tried again by the next projection; one left behind is a true fact, costing only its space. */
  def record(slotMemo: VenueSlotMemo): Unit = {
    val now = slotMemo.fingerprints
    RecordedSlotFingerprints.moved(recorded.get.getOrElse(Set.empty), now).foreach { case (added, removed) =>
      Try(fingerprints.update(added, removed)).fold(
        e => logger.warn("identity projection: recording the venue slot fingerprints failed; the next projection retries", e),
        _ => recorded.set(Some(now)))
    }
  }
}

object RecordedSlotFingerprints {
  /** What moved from the `known` fingerprints to the `now` ones, as the fingerprints to add and to drop: none when none did. */
  def moved(known: Set[Long], now: Set[Long]): Option[(Set[Long], Set[Long])] = Option.when(now != known)((now -- known, known -- now))
}
