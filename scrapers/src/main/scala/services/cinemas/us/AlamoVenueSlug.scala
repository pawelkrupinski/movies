package services.cinemas.us

/** An Alamo Drafthouse cinema's slug in its schedule's address. */
opaque type AlamoVenueSlug = String

object AlamoVenueSlug {
  def apply(value: String): AlamoVenueSlug = value
  extension (id: AlamoVenueSlug) def value: String = id
  given CanEqual[AlamoVenueSlug, AlamoVenueSlug] = CanEqual.derived
}
