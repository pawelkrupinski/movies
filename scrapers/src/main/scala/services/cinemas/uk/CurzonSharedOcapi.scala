package services.cinemas.uk

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.duration.*

import tools.concurrent.ExpiringSnapshot

/**
 * Curzon's whole estate in one ocapi answer. `film-screening-dates` and `showtimes/by-business-date` accept `siteIds`
 * repeated (probed live 2026-12-05, 15 venues: each venue's rows in the estate's answer are exactly its own answer's),
 * so the venues of a round share ONE dates call and ONE showtimes call a day instead of one of each per venue: about
 * 15 x 38 calls a scrape become 1 + 38. Each venue's client reads its own rows out of the shared answer
 * ([[VistaParser]] keeps the `siteId` it is asked for).
 *
 * An answer is kept for [[Ttl]]; the next venue to ask after that fetches it anew, one at a time (the rest are
 * answered from the last one meanwhile). A fetch that fails throws for that caller, which keeps its venue's last listing.
 *
 * @param siteIds every Curzon venue the catalog scrapes: the estate asked for
 * @param now     the clock, read once per call
 */
final class CurzonSharedOcapi(ocapi: VistaOcapi, siteIds: Seq[String], now: () => Instant) extends VistaSource {
  private type Held = (Instant, String)

  private val dates = new ExpiringSnapshot[Held]
  private val days  = new ConcurrentHashMap[String, ExpiringSnapshot[Held]]

  def screeningDates(siteId: String): String =
    fresh(dates, now(), VistaSource.datesUrl(VistaChain.Curzon, siteIds))

  def showtimes(siteId: String, dateKey: String): String = {
    val at = now()
    days.values.removeIf(held => held.peek.exists(CurzonSharedOcapi.stale(at)))
    fresh(days.computeIfAbsent(dateKey, _ => new ExpiringSnapshot[Held]), at, VistaSource.showtimesUrl(VistaChain.Curzon, dateKey, siteIds))
  }

  private def fresh(held: ExpiringSnapshot[Held], at: Instant, url: String): String =
    held.get(_.forall(CurzonSharedOcapi.stale(at)))(Some((at, ocapi.authorisedPage(url))))
      .map(_._2).getOrElse(throw new IllegalStateException(s"Curzon ocapi answer not available: $url"))
}

object CurzonSharedOcapi {

  /** Long enough that a round of the venues' queued day tasks shares one fetch of a day, short enough that no listing is minutes stale. */
  val Ttl: FiniteDuration = 10.minutes

  /** Whether an answer fetched at `held._1` is too old at `at`. */
  def stale(at: Instant)(held: (Instant, String)): Boolean = held._1.plusMillis(Ttl.toMillis).isBefore(at)
}
