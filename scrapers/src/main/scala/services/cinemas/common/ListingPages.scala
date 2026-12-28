package services.cinemas.common

import java.util.concurrent.TimeoutException

import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try}

import tools.ParallelDetailFetch

/**
 * The failure rule for a listing spread over several pages (one per day, month,
 * date window or event): a page that fails is left out and makes the LISTING
 * INCOMPLETE ([[ListingReads]]) — the others still carry most of the programme, but
 * the cache must not prune the films that only that page lists. EVERY page failing
 * means the source itself is down: that fails the scrape (red on /uptime, with its
 * cause) rather than coming back as an empty "0 showtimes" success — which reads
 * white, indistinguishable from a genuinely dormant venue.
 */
object ListingPages extends play.api.Logging {

  /** Throw the first failure when `attempts` is non-empty and none of them
   *  succeeded; otherwise report each failed one as a page the listing lacks. */
  def requireAnyReached[A](attempts: Iterable[Try[A]])(using ListingLedger): Unit =
    if attempts.nonEmpty && attempts.forall(_.isFailure) then attempts.collectFirst { case Failure(error) => error }.foreach[Unit](throw _)
    else reportFailed(attempts)


  /** Each of `keys`' pages read side by side ([[ParallelDetailFetch]], a few at a time), under
   *  [[requireAnyReached]]: the reads that answered, in `keys` order. One that failed or timed
   *  out drops only itself — and makes the listing incomplete — unless every one did. */
  def readEach[K, T](label: String, keys: Seq[K], urlOf: K => String,
                     timeout: FiniteDuration = PageTimeout)(read: String => T)(using ListingLedger): Seq[(K, T)] = {
    val distinct = keys.distinct
    val fetched  = ParallelDetailFetch.keyed(label, distinct, timeout)(urlOf)(url => Try(read(url)))
    val attempts = distinct.map(key => key -> fetched.getOrElse(key, Failure(new TimeoutException(s"$label: ${urlOf(key)} timed out"))))
    requireAnyReached(attempts.map(_._2))
    attempts.flatMap { case (key, attempt) => attempt.toOption.map(key -> _) }
  }

  /** The pages of a listing whose FIRST page already answered — later days, next pages,
   *  spillover pages: read side by side ([[ParallelDetailFetch]]), the ones that answered in
   *  `keys` order. A page that failed or timed out is left out and makes the listing
   *  incomplete; none of them failing the scrape, since the first page proved the source up. */
  def readMore[K, T](label: String, keys: Seq[K], urlOf: K => String, maxConcurrent: Int = 2,
                     timeout: FiniteDuration = PageTimeout)(read: String => T)(using ListingLedger): Seq[(K, T)] = {
    val attempts = attemptEach(label, keys, urlOf, maxConcurrent, timeout)(read)
    reportFailed(attempts.map(_._2))
    attempts.flatMap { case (key, attempt) => attempt.toOption.map(key -> _) }
  }

  /** A listing whose FIRST page says how many pages there are (a paging envelope's page count): page 1 read
   *  — its failure fails the scrape, the source answered nothing — then pages 2 to that count under
   *  [[readMore]]. Every page's items, in page order. */
  def readNumbered[P, T](label: String, urlOf: Int => String, pageCount: P => Int, items: P => Seq[T])
                        (read: String => P)(using ListingLedger): Seq[T] = {
    val first = read(urlOf(1))
    items(first) ++ readMore(label, 2 to pageCount(first), urlOf)(read).flatMap { case (_, page) => items(page) }
  }

  /** A listing read page after page, each page number's page (`read`) answered before the next is asked, until
   *  `more`, over every page read so far, says they end it. Page 1 failing fails the scrape -- the source answered
   *  nothing; a later page failing ends the walk with the pages before it, reported ([[reportFailed]]): the listing
   *  is incomplete. Whether another page follows is `more`'s decision over pages already read, never the reading's. */
  def walk[P](read: Int => P)(more: Seq[P] => Boolean)(using ListingLedger): Seq[P] = {
    @tailrec
    def from(number: Int, pages: Vector[P]): Vector[P] =
      Try(read(number)) match {
        case Success(page) =>
          val all = pages :+ page
          if more(all) then from(number + 1, all) else all
        case Failure(failure) if number == 1 => throw failure
        case failed                          => reportFailed(Seq(failed)); pages
      }
    from(1, Vector.empty)
  }

  /** A listing read WHOLE, page after page like [[walk]], or not at all: any page failing fails the scrape (a
   *  programme cut short would have its later pages' films pruned), and so does one that still has `more` after
   *  `maxPages` -- a feed ignoring its paging, never a programme -- failing with `runaway`. */
  def walkWhole[P](maxPages: Int, runaway: => String)(read: Int => P)(more: Seq[P] => Boolean): Seq[P] = {
    @tailrec
    def from(number: Int, pages: Vector[P]): Vector[P] = {
      val all = pages :+ read(number)
      if !more(all) then all
      else if number >= maxPages then throw new IllegalStateException(runaway)
      else from(number + 1, all)
    }
    from(1, Vector.empty)
  }

  /** Pages that only ENRICH films the listing already holds — a release year, a poster, an
   *  original title — read side by side like [[readMore]], every key's attempt returned in
   *  `keys` order. A failed one is NOT reported: no film is dropped for want of it, so it says
   *  nothing about what the cache may prune, and reporting it kept a venue whose one detail page
   *  always timed out from ever pruning. A caller that DOES drop a film for a failed page reports
   *  that page itself ([[reportFailed]]). */
  def readEnrichment[K, T](label: String, keys: Seq[K], urlOf: K => String, maxConcurrent: Int = 2,
                           timeout: FiniteDuration = PageTimeout)(read: String => T): Seq[(K, Try[T])] = {
    val attempts = attemptEach(label, keys, urlOf, maxConcurrent, timeout)(read)
    attempts.foreach((key, attempt) => attempt.failed.foreach(warnUnenriched(label, key, _)))
    attempts
  }

  /** The one enrichment read a scrape makes outside a batch (a room list, a canonical link): its value, or `None`
   *  when it failed -- seen as a WARN, like a failed [[readEnrichment]] page, and never reported to the ledger. */
  def readOptional[T](label: String)(read: => T): Option[T] =
    Try(read) match {
      case Success(value)   => Some(value)
      case Failure(failure) => warnUnenriched(label, "page", failure); None
    }

  private def warnUnenriched(label: String, key: Any, failure: Throwable): Unit =
    logger.warn(s"$label: $key failed, carrying on without it: ${failure.getClass.getSimpleName}: ${failure.getMessage}")

  private def attemptEach[K, T](label: String, keys: Seq[K], urlOf: K => String, maxConcurrent: Int,
                                timeout: FiniteDuration)(read: String => T): Seq[(K, Try[T])] = {
    val distinct = keys.distinct
    val fetched  = ParallelDetailFetch.keyed(label, distinct, timeout, maxConcurrent)(urlOf)(url => Try(read(url)))
    distinct.map(key => key -> fetched.getOrElse(key, Failure(new TimeoutException(s"$label: ${urlOf(key)} timed out"))))
  }

  /** Report each failed page of a listing whose other pages answered, without failing it. */
  def reportFailed(attempts: Iterable[Try[?]])(using ListingLedger): Unit = attempts.foreach(_.failed.foreach(ListingReads.pageFailed(_)))

  private val PageTimeout: FiniteDuration = 30.seconds
  /** For a venue whose pages answer slowly: the explicit `timeout` of its reads. */
  val SlowPageTimeout: FiniteDuration = 1.minute
}
