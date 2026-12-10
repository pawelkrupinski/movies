package services.cinemas.uk

/** A cinema's site id in a chain's Vista ocapi ([[VistaChain]]). */
opaque type VistaSiteId = String

object VistaSiteId {
  def apply(value: String): VistaSiteId = value
  extension (id: VistaSiteId) def value: String = id
  given CanEqual[VistaSiteId, VistaSiteId] = CanEqual.derived
}
