package services.cinemas.uk

/** A cast or crew member's id in a Vista answer's `relatedData`, which a film's credits name. */
opaque type VistaPersonId = String

object VistaPersonId {
  def apply(value: String): VistaPersonId = value
  extension (id: VistaPersonId) def value: String = id
  given CanEqual[VistaPersonId, VistaPersonId] = CanEqual.derived
}
