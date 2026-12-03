package services.cinemas.uk

import scala.concurrent.duration.*

import services.cinemas.uk.PicturehouseParser.ScheduledFilm
import tools.{HttpFetch, HttpRead, Stopwatch}
import tools.concurrent.ExpiringSnapshot

/**
 * Picturehouse's chain-wide schedule ([[PicturehouseParser]]), fetched ONCE for every Picturehouse venue: the one
 * `scheduled-movies-ajax` answer (6 MB for 25 cinemas) holds all their programmes, so each venue's scrape in a round
 * reads the schedule the first of them fetched instead of asking again. A schedule older than [[Ttl]] is fetched anew
 * by the next scrape to ask (one at a time: the rest are answered from the last one meanwhile); one whose fetch fails
 * throws for that scrape, which keeps the venue's last listing.
 */
final class PicturehouseSchedule(http: HttpFetch, stopwatch: Stopwatch) {
  // The schedule and the monotonic reading it was fetched at (a stopwatch, not the wall clock: the age of a body is a
  // duration, and the scrape's own clock reads stay the client's one `today`).
  private val held = new ExpiringSnapshot[(Long, Seq[ScheduledFilm])]

  /** The schedule, fetched anew when none is held or the held one is older than [[Ttl]]. */
  def films(): Seq[ScheduledFilm] = {
    val at    = stopwatch.nanoTime()
    val stale = (current: Option[(Long, Seq[ScheduledFilm])]) => current.forall { case (fetchedAt, _) => at - fetchedAt > PicturehouseSchedule.Ttl.toNanos }
    held.get(stale)(Some((at, PicturehouseParser.parse(HttpRead.postPage(http, PicturehouseSchedule.Url, "", "application/x-www-form-urlencoded")))))
      .map(_._2).getOrElse(throw new IllegalStateException("Picturehouse schedule not available"))
  }
}

object PicturehouseSchedule {
  val Url = s"${PicturehouseClient.Domain}/api/scheduled-movies-ajax"

  /** Long enough that a round of the 25 venues shares one fetch, short enough that no listing is minutes stale. */
  val Ttl: FiniteDuration = 3.minutes
}
