package services.cinemas.pl

/** A cinema's id at Cinema1. */
opaque type Cinema1Id = String

object Cinema1Id {
  def apply(value: String): Cinema1Id = value
  extension (id: Cinema1Id) def value: String = id
  given CanEqual[Cinema1Id, Cinema1Id] = CanEqual.derived
}
