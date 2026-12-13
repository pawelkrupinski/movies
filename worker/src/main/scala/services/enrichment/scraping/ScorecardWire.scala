package services.enrichment.scraping

import _root_.tools.WireReads.lenient
import play.api.libs.json.*

/** The shape of Rotten Tomatoes' `media-scorecard-json` island: `criticsScore.score`, a number or numeric text, kept as sent. */
object ScorecardWire {

  final case class CriticsScore(score: Option[JsValue])

  final case class Scorecard(criticsScore: Option[CriticsScore])

  given Reads[CriticsScore] = lenient[JsValue]("score").map(CriticsScore.apply)
  given Reads[Scorecard]    = lenient[CriticsScore]("criticsScore").map(Scorecard.apply)
}
