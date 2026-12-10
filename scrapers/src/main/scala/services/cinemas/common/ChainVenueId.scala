package services.cinemas.common

/** The id a chain's own venue list knows a venue by, whichever chain's ([[CinemaScraper.chainVenueId]]): what the online roster audit looks the venue up by. */
opaque type ChainVenueId = String

object ChainVenueId {
  def apply(value: String): ChainVenueId = value
  extension (id: ChainVenueId) def value: String = id
  given CanEqual[ChainVenueId, ChainVenueId] = CanEqual.derived
}
