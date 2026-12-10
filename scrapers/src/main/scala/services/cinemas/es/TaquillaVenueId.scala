package services.cinemas.es

/** A cinema's id at taquilla.com. */
opaque type TaquillaVenueId = String

object TaquillaVenueId {
  def apply(value: String): TaquillaVenueId = value
  extension (id: TaquillaVenueId) def value: String = id
  given CanEqual[TaquillaVenueId, TaquillaVenueId] = CanEqual.derived
}
