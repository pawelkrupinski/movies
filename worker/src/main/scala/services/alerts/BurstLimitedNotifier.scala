package services.alerts

import java.time.{Clock, Instant}

import scala.concurrent.duration.FiniteDuration

/** How many pages a [[BurstLimitedNotifier]] lets through per `window`. */
final case class AlertBurst(max: Int, window: FiniteDuration)

/**
 * Caps a per-venue page stream at `burst.max` messages per `burst.window`.
 *
 * Per-venue pages are right one venue at a time and useless in bulk: when a
 * whole aggregator fails, every venue on it hands over to its fallback at once
 * (~1,135 German venues on Filmstarts), and each would page ENTER and later
 * RECOVERED. The first page past the limit says pages are being held, once; the
 * rest wait silently until the window turns, when the count of what was held
 * goes out ahead of the next page. The aggregate is what `/uptime` and the
 * fallback-saturation alert are for.
 */
final class BurstLimitedNotifier(deliver: String => Unit, burst: AlertBurst, clock: Clock, kind: String) {
  // The window, one immutable value moved by compare-and-set: the pure `admit` decides, and the pages go out after.
  private val window = new java.util.concurrent.atomic.AtomicReference(BurstLimit.Window.Fresh)

  def send(message: String): Unit = {
    val now = clock.instant()
    admitted(message, now).foreach(deliver)
  }

  @scala.annotation.tailrec
  private def admitted(message: String, now: Instant): List[String] = {
    val current       = window.get()
    val (next, pages) = BurstLimit.admit(current, now, message, burst, kind)
    if (window.compareAndSet(current, next)) pages else admitted(message, now)
  }
}

/** The burst limit's decision, over the window's counts alone. */
object BurstLimit {
  /** The current window: when it began (`Instant.MIN` before the first page), pages sent in it, pages held back. */
  final case class Window(start: Instant, sent: Int, held: Int)
  object Window { val Fresh: Window = Window(Instant.MIN, 0, 0) }

  /** The window after `message` arrives at `now`, and the pages to deliver: a window that has run out first reports what
   *  it held back; the first `burst.max` pages go through, the first one past it brings the "holding the rest" notice. */
  def admit(window: Window, now: Instant, message: String, burst: AlertBurst, kind: String): (Window, List[String]) = {
    val (current, carried) =
      if (window.start == Instant.MIN || !now.isBefore(window.start.plusMillis(burst.window.toMillis))) {
        val report = Option.when(window.held > 0)(s"ℹ️ ${window.held} $kind page(s) were held back in the last window of ${burst.window}.")
        (Window(now, 0, 0), report.toList)
      } else (window, Nil)
    if (current.sent < burst.max) (current.copy(sent = current.sent + 1), carried :+ message)
    else {
      val held = current.copy(held = current.held + 1)
      if (held.held == 1) (held, carried :+ s"⚠️ More than ${burst.max} $kind pages within ${burst.window} — holding the " +
        "rest. Many venues failing at once usually means their aggregator is down: see /uptime.")
      else (held, carried)
    }
  }
}

final class BurstLimitedPager(deliver: TelegramAlertKind => String => Unit, burst: AlertBurst, clock: Clock) {
  private val limiters = new java.util.concurrent.ConcurrentHashMap[TelegramAlertKind, BurstLimitedNotifier]()

  def pagerFor(kind: TelegramAlertKind): String => Unit =
    limiters.computeIfAbsent(kind, k => new BurstLimitedNotifier(deliver(k), burst, clock, k.value)).send
}
