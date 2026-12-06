package services.cinemas.common

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

/**
 * Whether one scrape read its whole listing — decided from the outcome of every page read,
 * never declared by a client.
 *
 * A listing spread over pages (days, months, events, film detail pages that carry the
 * showtimes) used to tolerate a failed page: the other pages still carry most of the
 * programme. But the listing then went to the cache as COMPLETE, and the cache's prune reads
 * a film's absence from a complete listing as "it stopped screening" — so every film that
 * lived only on the page that failed was deleted on an upstream blip. Now every page a shared
 * walk reads reports here: a page that failed makes the listing incomplete, the cache keeps
 * that page's films (`ScrapeHealth.breadth`), and only a scrape whose every page answered can
 * prune. A scrape whose EVERY page failed still throws ([[ListingPages.requireAnyReached]]).
 *
 * The ledger is one scrape attempt's value, passed down as a context parameter (`using ListingReads`) from where
 * [[during]] opens it -- `CinemaScraper.fetchWithSource`, each attempt of `RetryingCinemaScraper` and
 * `SourceFallbackScraper`, and the chunk pipeline per plan and per chunk -- through every frame to the walks
 * ([[ListingPages]], [[ScrapeHorizon]], [[DayPickerProgramme]]), which record into it. A thread hop needs nothing: the
 * closure holds the value. `CinemaScraper.fetch`'s default, [[ListingReads.Unread]], is the one entry point that reads
 * nothing (a spec driving a client): there a record is dropped. There is no way to mark a listing complete: a ledger
 * starts complete and can only lose that.
 *
 * How to use, writing a client: a method that reads pages takes `(using ListingReads)` and hands it on; walk a paged
 * listing through [[ListingPages]], [[ScrapeHorizon]] or [[DayPickerProgramme]] and it is recorded for you. A page read
 * by hand that fails and is skipped must say so -- `ListingReads.pageFailed(e)` (or `ListingPages.reportFailed(attempts)`
 * over a batch of `Try`s) -- never `Try(page).toOption` / `getOrElse(Nil)`, which turns the lost page into films that
 * stopped screening. The scraper wrappers open the ledger; a client never calls [[during]] or [[attempt]] itself.
 */
sealed trait ListingReads {
  /** Every page read so far answered. */
  def complete: Boolean

  /** The page failures, in the order they were recorded — for a log line. */
  def failed: Seq[Throwable]

  private[common] def record(failure: Throwable): Unit
}

object ListingReads extends play.api.Logging {

  /** One scrape attempt's ledger. */
  private final class Ledger extends ListingReads {
    private val failures = new ConcurrentLinkedQueue[Throwable]()
    def complete: Boolean      = failures.isEmpty
    def failed: Seq[Throwable] = failures.asScala.toSeq
    private[common] def record(failure: Throwable): Unit = { failures.add(failure); () }
  }

  /** The ledger of a scrape no wrapper opened one for (`CinemaScraper.fetch`'s default: a spec driving a client): its
   *  page outcomes are read by no one, so a record is dropped. */
  object Unread extends ListingReads {
    def complete: Boolean      = true
    def failed: Seq[Throwable] = Nil
    private[common] def record(failure: Throwable): Unit = ()
  }

  /** Run `body` (one scrape attempt) in a fresh ledger, returning what it read alongside. */
  def during[A](body: ListingReads ?=> A): (A, ListingReads) = {
    val reads = new Ledger
    (body(using reads), reads)
  }

  /** [[during]], for an attempt that may be retried: its page failures reach the enclosing
   *  ledger only if it succeeds, so a failed attempt's half-read pages don't taint the retry. */
  def attempt[A](body: ListingReads ?=> A)(using enclosing: ListingReads): A = {
    val (result, reads) = during(body)
    reads.failed.foreach(enclosing.record)
    result
  }

  /** A page of the listing could not be read; the scrape carries on without it. A page the
   *  upstream answered is gone (404/410, `ReadOutcome.isAbsent`) is an answer — nothing is
   *  listed there — and leaves the listing complete. */
  def pageFailed(failure: Throwable)(using reads: ListingReads): Unit =
    if (tools.ReadOutcome.isAbsent(failure)) logger.debug(s"a listing page is gone upstream: ${failure.getMessage}")
    else {
      logger.info(s"a listing page failed, so the listing is incomplete: ${failure.getClass.getSimpleName}: ${failure.getMessage}")
      reads.record(failure)
    }
}
