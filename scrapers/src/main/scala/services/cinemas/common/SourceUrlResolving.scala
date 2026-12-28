package services.cinemas.common

import java.util.concurrent.TimeoutException

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.control.NonFatal

/** A scraper whose canonical public page is resolved over the network rather than derived from its base URL — a
 *  Filmweb venue's `/showtimes/<City>/<Name>-<id>`, whose city and name only Filmweb's `/info` knows. Reached through
 *  [[CinemaScraper.sourceUrlResolving]], never a type test. */
trait SourceUrlResolving {
  def cinema: models.Cinema
  /** The canonical page, or `None` when it could not be resolved (the scraper's static `sourceUrl` stays). */
  def resolveSourceUrl(): Option[String]
}

/** Resolves the canonical /uptime link of every [[SourceUrlResolving]] scraper, in parallel on `executionContext`
 *  (the wiring bounds it, keeping us well under the upstream's soft limits) and tolerant — a venue whose resolve fails
 *  is simply absent, keeping its static `sourceUrl`; past `timeout` overall none is, so a slow or down upstream cannot
 *  stall worker boot. */
final class SourceUrlResolution(executionContext: ExecutionContext, timeout: FiniteDuration = SourceUrlResolution.DefaultTimeout) extends play.api.Logging {

  /** `cinema displayName -> canonical URL` for the resolvable scrapers among `scrapers`. */
  def resolveAll(scrapers: Seq[CinemaScraper]): Map[String, String] = {
    val resolving = scrapers.flatMap(_.sourceUrlResolving)
    if resolving.isEmpty then Map.empty
    else {
      val resolved = canonical(resolveEach(resolving))
      logger.debug(s"source URLs: resolved ${resolved.size}/${resolving.size} canonical links")
      resolved
    }
  }

  /** Each scraper asked for its link side by side; none at all when the batch outlasts `timeout`. */
  private def resolveEach(resolving: Seq[SourceUrlResolving]): Seq[(String, Option[String])] = {
    given ExecutionContext = executionContext
    val futures = resolving.map(resolveOne)
    try Await.result(Future.sequence(futures), timeout)
    catch { case _: TimeoutException => logger.warn("source-url resolve timed out; using fallbacks"); Seq.empty }
  }

  /** One scraper asked for its link; one whose resolve throws keeps its static link and spares the others. */
  private def resolveOne(r: SourceUrlResolving)(using ExecutionContext): Future[(String, Option[String])] =
    Future(r.cinema.displayName -> r.resolveSourceUrl()).recover { case NonFatal(e) =>
      logger.warn(s"source-url resolve failed for ${r.cinema.displayName}: ${e.getMessage}; using its fallback")
      r.cinema.displayName -> None
    }

  private def canonical(pairs: Seq[(String, Option[String])]): Map[String, String] =
    pairs.collect { case (name, Some(url)) => name -> url }.toMap
}

object SourceUrlResolution {
  private val DefaultTimeout = 60.seconds
}
