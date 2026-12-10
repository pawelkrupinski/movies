package services.cinemas.uk

/** A cinema's id at Picturehouse. */
opaque type PicturehouseCinemaId = String

object PicturehouseCinemaId {
  def apply(value: String): PicturehouseCinemaId = value
  extension (id: PicturehouseCinemaId) def value: String = id
  given CanEqual[PicturehouseCinemaId, PicturehouseCinemaId] = CanEqual.derived
}
