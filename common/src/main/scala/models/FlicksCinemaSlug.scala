package models

/** A cinema's slug on Flicks: what its page and its sessions are asked by. */
opaque type FlicksCinemaSlug = String

object FlicksCinemaSlug {
  def apply(value: String): FlicksCinemaSlug = value
  extension (id: FlicksCinemaSlug) def value: String = id
  given CanEqual[FlicksCinemaSlug, FlicksCinemaSlug] = CanEqual.derived
}
