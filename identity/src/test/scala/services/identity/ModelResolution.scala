package services.identity

import services.identity.measures.{Resolution, ResolverDecision}

/** The model's resolution of `decisions` alone, as a stage after it is handed one: each listing in its decision's family,
 *  no edges, questions, lookups or films. */
object ModelResolution {
  def of(decisions: ResolverDecision*): Resolution = {
    val familyOf = decisions.zipWithIndex.flatMap { case (decision, family) => decision.members.map(_ -> family) }.toMap
    Resolution(decisions, familyOf.size, familyOf, Nil, Nil, 0, 0, 0, 0, 0, Map.empty)
  }
}
