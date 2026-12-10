package services.cinemas.pl

/** A cinema's id at Cinema City (its `externalCode`), e.g. `1085`. */
opaque type CinemaCityId = String

object CinemaCityId {
  def apply(value: String): CinemaCityId = value
  extension (id: CinemaCityId) def value: String = id
  given CanEqual[CinemaCityId, CinemaCityId] = CanEqual.derived
}
