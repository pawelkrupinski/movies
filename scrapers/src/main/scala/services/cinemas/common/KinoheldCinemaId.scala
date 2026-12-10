package services.cinemas.common

/** A cinema's id at kinoheld. */
opaque type KinoheldCinemaId = String

object KinoheldCinemaId {
  def apply(value: String): KinoheldCinemaId = value
  extension (id: KinoheldCinemaId) def value: String = id
  given CanEqual[KinoheldCinemaId, KinoheldCinemaId] = CanEqual.derived
}
