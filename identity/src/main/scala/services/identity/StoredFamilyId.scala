package services.identity

/**
 * A family of the incremental model as the store files it (CLAUDE.md, "Typed ids, not strings"): its smallest listing,
 * serialised ([[StoredFamily.idOf]]), stable for as long as that listing is its member. What `identity_model_families`
 * holds it under, and what each listing's trace names its family by.
 */
opaque type StoredFamilyId = String

object StoredFamilyId {
  def apply(value: String): StoredFamilyId = value
  extension (id: StoredFamilyId) def value: String = id
  given CanEqual[StoredFamilyId, StoredFamilyId] = CanEqual.derived
  given Ordering[StoredFamilyId] = Ordering.String
}
