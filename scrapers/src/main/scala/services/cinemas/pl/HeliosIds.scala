package services.cinemas.pl

/** A Helios cinema's id in the chain's REST API (a UUID). */
opaque type HeliosSourceId = String

object HeliosSourceId {
  def apply(value: String): HeliosSourceId = value
  extension (id: HeliosSourceId) def value: String = id
  given CanEqual[HeliosSourceId, HeliosSourceId] = CanEqual.derived
}

/** A town's slug in a Helios page's address (`/poznan/kino-helios/...`). */
opaque type HeliosCitySlug = String

object HeliosCitySlug {
  def apply(value: String): HeliosCitySlug = value
  extension (id: HeliosCitySlug) def value: String = id
  given CanEqual[HeliosCitySlug, HeliosCitySlug] = CanEqual.derived
}

/** A cinema's slug in a Helios page's address, under its town's. */
opaque type HeliosCinemaSlug = String

object HeliosCinemaSlug {
  def apply(value: String): HeliosCinemaSlug = value
  extension (id: HeliosCinemaSlug) def value: String = id
  given CanEqual[HeliosCinemaSlug, HeliosCinemaSlug] = CanEqual.derived
}
