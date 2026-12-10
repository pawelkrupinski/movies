package models

/** A Wikidata entity's id (`Q83495`; CLAUDE.md, "Typed ids, not strings"). */
opaque type WikidataId = String

object WikidataId {
  def apply(value: String): WikidataId = value
  extension (id: WikidataId) def value: String = id
  given CanEqual[WikidataId, WikidataId] = CanEqual.derived
}
