package services.identity.measures

/**
 * A stage work -- an opera, a ballet -- as [[StageWorks]] files it (CLAUDE.md, "Typed ids, not strings"): its Wikidata id, or
 * the name a hand-kept row gives it. One id whatever language a billing names the work in.
 */
opaque type StageWorkId = String

object StageWorkId {
  def apply(value: String): StageWorkId = value
  extension (id: StageWorkId) def value: String = id
  given CanEqual[StageWorkId, StageWorkId] = CanEqual.derived
  given Ordering[StageWorkId] = Ordering.String
}
