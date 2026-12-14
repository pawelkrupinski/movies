package services.auth

import scala.util.{Failure, Success, Try}

import play.api.Logging
import services.facebook.{AppUsage, FacebookUsageBrake}
import tools.{ForwardingHttpFetch, HttpFetch, HttpReply, HttpStatusException}

/**
 * A decorator over the Graph API calls a Facebook sign-in makes (the token exchange, `/me`, `debug_token`): each
 * reply's `X-App-Usage` header goes to the fleet's [[FacebookUsageBrake]]. They spend the same
 * hourly allowance as the worker's re-scrapes, which only learned of them from the next
 * re-scrape's reading — after deciding to send it. A sign-in cannot wait, so a reading at the
 * ceiling holds the re-scrapes instead.
 *
 * A non-2xx answer still throws [[HttpStatusException]] from `underlying`, after its usage is reported from the
 * exception's headers: Facebook reports it on refusals too.
 */
class FacebookUsageReporting(underlying: HttpFetch, brake: FacebookUsageBrake) extends ForwardingHttpFetch with Logging {
  protected def around[T](url: String)(call: HttpFetch => T): T = call(underlying)
  protected def next(url: String): HttpFetch = underlying

  // The reply members are the ones that carry headers; the body-only ones read through them.
  override def getReply(url: String, headers: Map[String, String]): HttpReply = reporting(underlying.getReply(url, headers))
  override def postReply(url: String, body: String, contentType: String): HttpReply =
    reporting(underlying.postReply(url, body, contentType))
  override def get(url: String): String = getReply(url, Map.empty).body
  override def get(url: String, headers: Map[String, String]): String = getReply(url, headers).body
  override def post(url: String, body: String, contentType: String): String = postReply(url, body, contentType).body

  private def reporting(call: => HttpReply): HttpReply =
    try {
      val reply = call
      AppUsage.ofHeaders(reply.headers).foreach(report)
      reply
    } catch {
      case refusal: HttpStatusException =>
        AppUsage.ofHeaders(refusal.headers).foreach(report)
        throw refusal
    }

  // The hold is the fleet's re-scrapes' business, never the sign-in's: a fleet database that cannot
  // be written is logged, and the sign-in goes on.
  private def report(usage: AppUsage): Unit =
    FacebookUsageReporting.holdReport(usage, Try(brake.observe(usage))).foreach(_.writeTo(logger))
}

object FacebookUsageReporting {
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
