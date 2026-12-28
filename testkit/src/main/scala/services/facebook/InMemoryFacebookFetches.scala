package services.facebook

import java.time.Instant

import scala.jdk.CollectionConverters.*

/** [[FacebookFetches]] in a map — what a spec's web recorder and worker drain share, the way
 *  the fleet shares the Mongo collection. Same contract, pinned by `FacebookFetchesContractSpec`. Each fetch is
 *  kept as [[MongoFacebookFetches]] stores it, written to BSON and read back. */
class InMemoryFacebookFetches extends FacebookFetches {
  private val fetches = new java.util.concurrent.ConcurrentHashMap[String, Instant]
  private def stored(url: String, at: Instant) = MongoFacebookFetches.fetchedAtOf(tools.BsonRoundTrip(MongoFacebookFetches.encode(url, at)))
    .getOrElse(org.scalatest.Assertions.fail(s"the stored fetch of $url has no fetchedAt"))

  def record(fetched: Map[String, Instant]): Unit =
    fetched.foreach { case (url, written) =>
      val at = stored(url, written)
      fetches.merge(url, at, (kept, incoming) => if kept.isAfter(incoming) then kept else incoming); ()
    }

  def fetchedSince(urls: Seq[String], since: Instant): Set[String] =
    urls.filter(url => Option(fetches.get(url)).exists(!_.isBefore(since))).toSet

  /** Every page recorded, with its latest fetch. */
  def recorded: Map[String, Instant] = fetches.asScala.toMap
}
