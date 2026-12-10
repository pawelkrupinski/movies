package services.cinemas.uk

/** A cinema's site id on the INDY platform: the header every request names it by. */
opaque type IndySiteId = String

object IndySiteId {
  def apply(value: String): IndySiteId = value
  extension (id: IndySiteId) def value: String = id
  given CanEqual[IndySiteId, IndySiteId] = CanEqual.derived
}
