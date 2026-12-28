package services.sharecards

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** [[FacebookRescrapeStore]] in a map — what several simulated workers share in a spec, the way
 *  the fleet shares the Mongo collection. Same contract, pinned by `FacebookRescrapeStoreContractSpec`. Each entry is
 *  kept as [[MongoFacebookRescrapeStore]] stores it, written to BSON and read back. */
open class InMemoryFacebookRescrapeStore extends FacebookRescrapeStore {
  // key -> (entry, enqueued at)
  private val entries  = collection.mutable.LinkedHashMap.empty[String, (RescrapeEntry, Instant)]
  private def put(key: String, entry: RescrapeEntry, enqueued: Instant): Unit = {
    val stored = tools.BsonRoundTrip(MongoFacebookRescrapeStore.entryDocument(entry, enqueued))
    entries(key) = (MongoFacebookRescrapeStore.entryOf(stored), MongoFacebookRescrapeStore.enqueuedAtOf(stored))
  }
  private val serial = new tools.concurrent.SerialRunner // the store's one writer: each call runs whole, in turn
  private var nextSlot = Option.empty[Instant]
  // key -> the latest due time a request asked for since the entry was last claimed
  private val askedAgain = collection.mutable.Map.empty[String, Instant]

  def add(added: Seq[RescrapeEntry]): Int = serial.run {
    added.count { e =>
      entries.get(e.key) match {
        case Some((waiting, enqueued)) =>
          val promoted = if e.kind == RescrapeKind.Page then waiting.copy(target = e.target) else waiting
          put(e.key, if e.notBefore.isAfter(waiting.notBefore) then promoted.copy(notBefore = e.notBefore) else promoted, enqueued)
          askedAgain(e.key) = askedAgain.get(e.key).filter(_.isAfter(e.notBefore)).getOrElse(e.notBefore)
          false
        case None =>
          put(e.key, e.copy(attempts = 0), e.notBefore)
          true
      }
    }
  }

  private def due(country: String, kind: RescrapeKind, now: Instant) =
    entries.values.filter { case (e, _) => e.country == country && e.kind == kind && !e.notBefore.isAfter(now) }

  def hasDue(country: String, kind: RescrapeKind, now: Instant): Boolean = serial.run(due(country, kind, now).nonEmpty)

  def claim(country: String, kind: RescrapeKind, now: Instant, lease: FiniteDuration): Option[RescrapeEntry] = serial.run {
    due(country, kind, now).toSeq.sortBy(_._2).headOption.map { case (e, enqueued) =>
      val claimed = e.copy(notBefore = now.plusMillis(lease.toMillis), attempts = e.attempts + 1)
      put(e.key, claimed, enqueued)
      askedAgain.remove(e.key)
      claimed
    }
  }

  private def ifStillClaimed(claimed: RescrapeEntry)(f: Instant => Unit): Unit =
    entries.get(claimed.key).filter(_._1.attempts == claimed.attempts).foreach { case (_, enqueued) => f(enqueued) }

  def complete(claimed: RescrapeEntry): Unit = serial.run(ifStillClaimed(claimed) { enqueued =>
    askedAgain.remove(claimed.key) match {
      case Some(at) => put(claimed.key, claimed.copy(notBefore = at, attempts = 0), enqueued)
      case None     => entries.remove(claimed.key)
    }
  })

  def retry(claimed: RescrapeEntry, at: Instant, refund: services.tasks.AttemptRefund): Unit = serial.run {
    ifStillClaimed(claimed)(enqueued =>
      put(claimed.key, claimed.copy(notBefore = at, attempts = if refund == services.tasks.AttemptRefund.Keep then claimed.attempts else claimed.attempts - 1), enqueued))
  }

  def takeSlot(now: Instant, spacing: FiniteDuration, slack: FiniteDuration): Boolean = serial.run {
    val due = nextSlot.forall(!_.isAfter(now))
    if due then {
      val floor = now.minusMillis(slack.toMillis)
      nextSlot = Some(nextSlot.filter(_.isAfter(floor)).getOrElse(floor).plusMillis(spacing.toMillis))
    }
    due
  }

  def holdSlots(until: Instant): Unit = serial.run { nextSlot = Some(nextSlot.fold(until)(s => if s.isAfter(until) then s else until)) }

  def waitingPages(country: String): Long = serial.run(entries.values.count { case (e, _) => e.country == country && RescrapeKind.Pages.contains(e.kind) }.toLong)

  /** Test seam: every waiting entry. */
  def waiting: Seq[RescrapeEntry] = serial.run(entries.values.map(_._1).toSeq)
}
