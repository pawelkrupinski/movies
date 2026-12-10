package services.auth

import java.net.URI
import java.net.http.HttpRequest

import scala.util.{Failure, Success, Try}

import play.api.Logging
import services.facebook.{AppUsage, FacebookGraphClient, FacebookUsageBrake}
import tools.{GetOnlyHttpFetch, HttpStatusException}

/**
 * The Graph API calls a Facebook sign-in makes (the token exchange, `/me`, `debug_token`), each
 * reporting Facebook's `X-App-Usage` to the fleet's [[FacebookUsageBrake]]. They spend the same
 * hourly allowance as the worker's re-scrapes, which only learned of them from the next
 * re-scrape's reading — after deciding to send it. A sign-in cannot wait, so a reading at the
 * ceiling holds the re-scrapes instead.
 *
 * GET only, as the sign-in clients are; a non-2xx answer throws [[HttpStatusException]], as
 * `RealHttpFetch`'s does, after its usage is reported: Facebook reports it on refusals too.
 */
class FacebookGraphFetch(brake: FacebookUsageBrake, tls: javax.net.ssl.SSLContext) extends GetOnlyHttpFetch with Logging {
  private val graph = new FacebookGraphClient(tls)

  def get(url: String): String = {
    val response = graph.send(HttpRequest.newBuilder(URI.create(url)).GET())
    response.usage.foreach(report)
    if (response.status / 100 == 2) response.body
    else throw new HttpStatusException(response.status, "GET", url, None)
  }

  // The hold is the fleet's re-scrapes' business, never the sign-in's: a fleet database that cannot
  // be written is logged, and the sign-in goes on.
  private def report(usage: AppUsage): Unit =
    FacebookGraphFetch.holdReport(usage, Try(brake.observe(usage))).foreach(_.writeTo(logger))
}

object FacebookGraphFetch {
  /** One line of the log, at WARN or INFO. */
  private[auth] enum Notice(val text: String) {
    case Info(line: String) extends Notice(line)
    case Warning(line: String) extends Notice(line)

    def writeTo(logger: play.api.Logger): Unit = this match {
      case Info(line)    => logger.info(line)
      case Warning(line) => logger.warn(line)
    }
  }

  /** What a reading's report to the brake says, if anything. */
  private[auth] def holdReport(usage: AppUsage, observed: Try[Option[java.time.Instant]]): Option[Notice] = observed match {
    case Success(Some(until)) =>
      Some(Notice.Info(s"Facebook sign-in: Facebook says ${usage.percent}% of the app's hourly allowance is spent — the fleet's re-scrapes wait until $until"))
    case Success(None) => None
    case Failure(e)    =>
      Some(Notice.Warning(s"Facebook sign-in: could not hold the fleet's re-scrapes at ${usage.percent}% (${e.getClass.getSimpleName}: ${e.getMessage})"))
  }
}
