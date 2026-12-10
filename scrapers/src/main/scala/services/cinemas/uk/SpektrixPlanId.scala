package services.cinemas.uk

/** A seating plan's id in a Spektrix client's box office: the room a performance is booked in. */
opaque type SpektrixPlanId = String

object SpektrixPlanId {
  def apply(value: String): SpektrixPlanId = value
  extension (id: SpektrixPlanId) def value: String = id
  given CanEqual[SpektrixPlanId, SpektrixPlanId] = CanEqual.derived
}
