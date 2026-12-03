package tools

import java.time.{Clock, Instant}

import scala.concurrent.duration.FiniteDuration
import scala.util.control.NonFatal

import play.api.Logging
import tools.concurrent.ExpiringSnapshot

/** A lookup read once and kept for the process's life, like a lazy val — except that a read that FAILS is not kept:
 *  `fallback` stands in, the failure is logged, and the read is tried again on the first ask `retryAfter` later. For a
 *  boot-time lookup whose one failed read (a network hiccup) must not stand for the life of the process. Callers
 *  asking while a read runs wait for it, as on a lazy val. */
final class RetriedLookup[A](label: String, read: () => A, fallback: A, retryAfter: FiniteDuration, clock: Clock) extends Logging {
  // The value once a read succeeded; one caller reads at a time, the others waiting for it (as on a lazy val).
  private val held = new ExpiringSnapshot[A]
  private val nextTry = new java.util.concurrent.atomic.AtomicReference[Instant](Instant.MIN)

  /** The value read, or `fallback` while no read has succeeded. */
  def current: A = held.peek.getOrElse(firstValue())

  /** No read has succeeded yet: one now, unless the last failed less than `retryAfter` ago. */
  private def firstValue(): A = {
    val now = clock.instant()
    held.get(_.isEmpty && !now.isBefore(nextTry.get))(attempt(now)).getOrElse(fallback)
  }

  private def attempt(now: Instant): Option[A] =
    try Some(read())
    catch {
      case NonFatal(exception) =>
        val retryAt = now.plusMillis(retryAfter.toMillis)
        nextTry.set(retryAt)
        logger.warn(s"$label failed (${exception.getMessage}) — trying again after $retryAt.")
        None
    }
}
