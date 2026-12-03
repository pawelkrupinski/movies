package services.cinemas.uk

import java.time.Instant

import scala.concurrent.duration.*

import services.cinemas.uk.PicturehouseParser.ScheduledFilm
import tools.{HttpFetch, HttpRead}
import tools.concurrent.ExpiringSnapshot

/**
 * Picturehouse's chain-wide schedule ([[PicturehouseParser]]), fetched ONCE for every Picturehouse venue: the one
 * `scheduled-movies-ajax` answer (6 MB for 25 cinemas) holds all their programmes, so each venue's scrape in a round
 * reads the schedule the first of them fetched instead of asking again. A schedule older than [[Ttl]] is fetched anew
 * by the next scrape to ask (one at a time: the rest are answered from the last one meanwhile); one whose fetch fails
 * throws for that scrape, which keeps the venue's last listing.
 */
final class PicturehouseSchedule(http: HttpFetch) {
  private val held = new ExpiringSnapshot[(Instant, Seq[ScheduledFilm])]

  /** The schedule as of `at` (the scrape's one reading of the clock): fetched anew when none is held or the held one
   *  is older than [[Ttl]]. */
  def films(at: Instant): Seq[ScheduledFilm] = {
    val stale = (current: Option[(Instant, Seq[ScheduledFilm])]) =>
      current.forall { case (fetchedAt, _) => fetchedAt.plusMillis(PicturehouseSchedule.Ttl.toMillis).isBefore(at) }
    held.get(stale)(Some((at, PicturehouseParser.parse(HttpRead.postPage(http, PicturehouseSchedule.Url, "", "application/x-www-form-urlencoded")))))
      .map(_._2).getOrElse(throw new IllegalStateException("Picturehouse schedule not available"))
  }
}

object PicturehouseSchedule {
  val Url = s"${PicturehouseClient.Domain}/api/scheduled-movies-ajax"

  /** Long enough that a round of the 25 venues shares one fetch, short enough that no listing is minutes stale. */
  val Ttl: FiniteDuration = 3.minutes
}
