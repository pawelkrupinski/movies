package services.sharecards

import models.CardId

import java.time.Instant

import scala.util.{Failure, Success, Try}

import play.api.Logging
import services.facebook.FacebookFetches

/** A country's due films in the fleet's re-scrape queue expanded into their pages ([[RescrapeTarget.Page]], no quota:
 *  `pages` is a read-model read), each marked with whether Facebook holds a preview of it ([[FacebookFetches]]), so
 *  those go first. A film whose pages cannot be read waits and tries again, and is dropped after
 *  [[RescrapePacing.MaxAttempts]]. */
final class RescrapeFilmExpansion(store: FacebookRescrapeStore, pages: CardId => Seq[String], fetches: FacebookFetches,
                                  country: String) extends Logging {
  import RescrapePacing.*

  /** Expand the films due into their pages: [[tools.TickRun.Incomplete]] when one film's pages could not be read. */
  def expandDue(now: Instant): tools.TickRun = {
    Iterator.continually(store.claim(country, RescrapeKind.Film, now, Lease)).take(FilmsPerTick)
      .takeWhile(_.isDefined).flatten.map(expand(_, now))
      .foldLeft(tools.TickRun.Completed)((all, one) => if one == tools.TickRun.Incomplete then one else all)
  }

  private def expand(film: RescrapeEntry, now: Instant): tools.TickRun = {
    val filmId    = RescrapeFilmExpansion.filmIdOf(film)
    val expansion = RescrapeFilmExpansion.expansion(film, filmId, Try(previewed(pages(filmId), now)), country, now)
    expansion.warning.foreach(logger.warn(_))
    expansion.deferral.foreach(logger.info(_))
    val _ = store.add(expansion.pages) // the pages added: none new is fine
    expansion.retryAt.fold(store.complete(film))(store.retry(film, _, services.tasks.AttemptRefund.Keep))
    expansion.run
  }

  /** Each of `urls` with whether Facebook holds a preview of it — fetched within its preview's lifetime. */
  private def previewed(urls: Seq[String], now: Instant): Seq[(String, Boolean)] = {
    val seen = fetches.fetchedSince(urls, now.minusMillis(FacebookFetches.PreviewLifetime.toMillis))
    urls.map(url => url -> seen(url))
  }
}

object RescrapeFilmExpansion {
  import RescrapePacing.*

  /** What expanding one claimed film writes: its `pages` queued, then the film completed -- or, when `retryAt`, put back
   *  due then; `warning` / `deferral` are its log lines. */
  final case class Expansion(pages: Seq[RescrapeEntry], retryAt: Option[Instant], run: tools.TickRun,
                             warning: Option[String] = None, deferral: Option[String] = None)

  /** The film a claimed film entry names. */
  def filmIdOf(film: RescrapeEntry): CardId = film.target match {
    case RescrapeTarget.FilmPages(_, id) => id
    case other                           => CardId(other.key)
  }

  /** `film`'s expansion from its pages read at `now` (each with whether Facebook holds a preview): queued, or -- when they
   *  could not be read -- put back on its backoff, and dropped after [[RescrapePacing.MaxAttempts]]. */
  def expansion(film: RescrapeEntry, filmId: CardId, read: Try[Seq[(String, Boolean)]], country: String, now: Instant): Expansion =
    read match {
      case Success(urls) =>
        Expansion(urls.map { case (url, seen) => RescrapeEntry(country, RescrapeTarget.Page(url, seen), now) }, None, tools.TickRun.Completed)
      case Failure(e) if film.attempts >= MaxAttempts =>
        Expansion(Nil, None, tools.TickRun.Incomplete,
          warning = Some(s"share card: re-scrape of $filmId dropped, its pages could not be read ${film.attempts} times: ${e.getMessage}"))
      case Failure(e) =>
        Expansion(Nil, Some(now.plusMillis(backoff(film.attempts).toMillis)), tools.TickRun.Incomplete,
          deferral = Some(s"share card: re-scrape of $filmId deferred, its pages could not be read: ${e.getMessage}"))
    }
}
