package models

/**
 * A city page's name in its country's addresses (CLAUDE.md, "Typed ids, not strings"): `poznan` in `/pl/poznan/`, what
 * a [[City]] is looked up by and a [[CityScreening]] is filed under. It names a page within ONE country only: each owns its
 * own slugs. An address's segment is one before anything is known of it, so a slug may name no page.
 */
opaque type CitySlug = String

object CitySlug {
  def apply(value: String): CitySlug = value
  extension (slug: CitySlug) def value: String = slug
  given CanEqual[CitySlug, CitySlug] = CanEqual.derived
  given Ordering[CitySlug] = Ordering.String
  /** A JSON field holds it as the String it is (the read-model snapshot's documents). */
  given play.api.libs.json.Format[CitySlug] = play.api.libs.json.Format.of[String]
  /** A generated table of one slug's answer by another (a retired page's, an alias's), typed whole. */
  private[models] def table(slugs: Map[String, String]): Map[CitySlug, CitySlug] = slugs
}
