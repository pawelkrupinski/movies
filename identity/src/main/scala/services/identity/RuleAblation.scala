package services.identity

import services.identity.measures.DecisionTrace
import services.identity.vocabulary.{Denial, RuleId}

/** The identity rules a RULE ABLATION run switches off (`off`): each named as the identity trace names it
 *  (`accept:<rule>`, `veto:<id of its reason>`, `join:<kind>`, `apart:<id of its reason>`), or a family of them by a
 *  trailing `*` (`veto:vetoed-not-released-in-gb-as-namesake-*`). A rule switched off never accepts, never denies a
 *  candidate, and never makes a must-link or a cannot-link, so the next rule in line decides instead.
 *
 *  A value of the resolve ([[IdentityResolver.resolve]]'s `ablation`, held by its [[Acceptance]] and its constraint
 *  edges): only the ablation harness names one (`integration.IdentityRuleAblation`, `scripts/identity-rule-ablation`);
 *  production resolves under [[RuleAblation.None]], where every check is one empty-set test. The title rules need no
 *  switch here: the harness hands the resolver a normalizer built without them. */
final case class RuleAblation(off: Set[String]) {

  /** Is the rule the trace names `ruleId` switched off? */
  def disables(ruleId: RuleId): Boolean =
    off.nonEmpty && off.exists(name => if name.endsWith("*") then ruleId.value.startsWith(name.dropRight(1)) else name == ruleId.value)

  /** `denial`, unless the veto it is (`veto:<id of its why>`) is switched off. */
  private[identity] def live(denial: Option[Denial]): Option[Denial] =
    if denial.isEmpty || off.isEmpty then denial else denial.filterNot(d => disables(RuleId("veto:" + DecisionTrace.id(d.why))))
}

object RuleAblation {
  /** Every rule on: production's resolve, and every resolve but an ablation run's. */
  val None: RuleAblation = RuleAblation(Set.empty)
}
