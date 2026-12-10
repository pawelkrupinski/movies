package services.cinemas.common

/** A cinema's id on Vue's platform (`myvue.com`, CinemaxX), e.g. `10032`. */
opaque type VueCinemaId = String

object VueCinemaId {
  def apply(value: String): VueCinemaId = value
  extension (id: VueCinemaId) def value: String = id
  given CanEqual[VueCinemaId, VueCinemaId] = CanEqual.derived
}
