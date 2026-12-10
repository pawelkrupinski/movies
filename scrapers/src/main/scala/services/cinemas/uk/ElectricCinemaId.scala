package services.cinemas.uk

/** One of the Electric Cinema's venues, by its id in the site's data. */
opaque type ElectricCinemaId = String

object ElectricCinemaId {
  def apply(value: String): ElectricCinemaId = value
  extension (id: ElectricCinemaId) def value: String = id
  given CanEqual[ElectricCinemaId, ElectricCinemaId] = CanEqual.derived
}
