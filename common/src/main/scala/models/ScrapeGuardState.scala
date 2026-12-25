package models

import org.bson.{BsonDocument, BsonInt32, BsonString}

/** What the scrape-health guards remember about one venue between ticks.
 *
 *  `sourceKey` is the upstream listing (`CinemaScraper.sourceKey`) whose scrape last
 *  LANDED — the source the stored corpus came from, so a tick from a different source
 *  is a rewire rather than a degraded fetch (see [[ScrapeHealth.isRewire]]). `None`
 *  for a venue no scrape has recorded one for yet.
 *
 *  The two counters are how many ticks running each guard has rejected the venue
 *  (see [[ScrapeHealth.depth]] / [[ScrapeHealth.breadth]]). */
final case class ScrapeGuardState(
  sourceKey:         Option[String] = None,
  depthRejections:   Int            = 0,
  breadthRejections: Int            = 0
) derives CanEqual

object ScrapeGuardState {
  val Fresh: ScrapeGuardState = ScrapeGuardState()

  /** A state as the venue's archive document stores it, under its `guard` field. */
  def encode(state: ScrapeGuardState): BsonDocument = {
    val guard = new BsonDocument()
      .append("depthRejections", new BsonInt32(state.depthRejections))
      .append("breadthRejections", new BsonInt32(state.breadthRejections))
    state.sourceKey.foreach(key => guard.append("sourceKey", new BsonString(key)))
    guard
  }

  /** A stored state; a missing count reads as none. */
  def decode(guard: BsonDocument): ScrapeGuardState = {
    def int(name: String) = Option(guard.get(name)).filter(_.isInt32).map(_.asInt32.getValue).getOrElse(0)
    ScrapeGuardState(
      sourceKey         = Option(guard.get("sourceKey")).filter(_.isString).map(_.asString.getValue),
      depthRejections   = int("depthRejections"),
      breadthRejections = int("breadthRejections"))
  }
}

