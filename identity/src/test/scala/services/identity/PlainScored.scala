package services.identity

import services.identity.measures.{Candidate, Measure, MeasuredListing, Scored}
import services.identity.vocabulary.Denial

/** A candidate scored with none of the rules' flags raised -- no season or house production, not suggested only, not
 *  its search's sole result, within its own reach: what an acceptance spec starts from, raising the flag it tests with
 *  `copy`. */
object PlainScored {
  def apply(candidate: Candidate, probability: Double, measures: Map[String, Measure], denial: Option[Denial],
            listing: MeasuredListing, rank: Option[Int]): Scored =
    Scored(candidate, probability, measures, denial, listing, rank, seasonProduction = false, houseProduction = false,
      suggestedOnly = false, soleResult = false, ownReach = true)
}
