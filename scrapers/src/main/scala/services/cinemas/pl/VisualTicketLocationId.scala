package services.cinemas.pl

/** A location's id in a VisualTicket portal serving several. */
opaque type VisualTicketLocationId = Int

object VisualTicketLocationId {
  def apply(value: Int): VisualTicketLocationId = value
  extension (id: VisualTicketLocationId) def value: Int = id
  given CanEqual[VisualTicketLocationId, VisualTicketLocationId] = CanEqual.derived
}
