package services.cinemas.pl

/** A cinema's id at Multikino, e.g. `0011`. */
opaque type MultikinoCinemaId = String

object MultikinoCinemaId {
  def apply(value: String): MultikinoCinemaId = value
  extension (id: MultikinoCinemaId) def value: String = id
  given CanEqual[MultikinoCinemaId, MultikinoCinemaId] = CanEqual.derived
}
