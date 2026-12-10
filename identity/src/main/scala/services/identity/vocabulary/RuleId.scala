package services.identity.vocabulary

/**
 * An identity rule as a decision's trace names it (CLAUDE.md, "Typed ids, not strings"): its kind and its own name,
 * `accept:exact-top-hit`, `veto:seasonsapart`, `stage:fill:family.facts`, and a title rule's `title:<id>`. What a take-change
 * line, the rule-firing count, the identity trace and the per-rule contract all know a rule by.
 */
opaque type RuleId = String

object RuleId {
  def apply(value: String): RuleId = value
  extension (id: RuleId) def value: String = id
  given CanEqual[RuleId, RuleId] = CanEqual.derived
  given Ordering[RuleId] = Ordering.String
}
