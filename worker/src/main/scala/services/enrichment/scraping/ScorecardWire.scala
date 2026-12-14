package services.enrichment.scraping

import _root_.tools.WireReads.{lenient, numberOrText}
import play.api.libs.json.*

/** The shape of Rotten Tomatoes' `media-scorecard-json` island: `criticsScore.score`, a number or numeric text ([[tools.WireReads.numberOrText]]). */
object ScorecardWire {

  final case class CriticsScore(score: Option[Int])

  final case class Scorecard(criticsScore: Option[CriticsScore])

  given Reads[CriticsScore] = lenient[Int]("score")(using numberOrText).map(CriticsScore.apply)
  given Reads[Scorecard]    = lenient[CriticsScore]("criticsScore").map(Scorecard.apply)
}
