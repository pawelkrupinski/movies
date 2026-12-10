package services.cinemas.uk

/** A cinema's id on a site running the Jacro box office (the WTW chain, single venues). */
opaque type JacroCinemaId = String

object JacroCinemaId {
  def apply(value: String): JacroCinemaId = value
  extension (id: JacroCinemaId) def value: String = id
  given CanEqual[JacroCinemaId, JacroCinemaId] = CanEqual.derived
}
