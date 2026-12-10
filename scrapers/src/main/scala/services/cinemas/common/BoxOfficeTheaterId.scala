package services.cinemas.common

/** A cinema's id on Webedia's Gatsby box office (the platform Cineworld, Showcase and Everyman run on), e.g. `X06JR`. */
opaque type BoxOfficeTheaterId = String

object BoxOfficeTheaterId {
  def apply(value: String): BoxOfficeTheaterId = value
  extension (id: BoxOfficeTheaterId) def value: String = id
  given CanEqual[BoxOfficeTheaterId, BoxOfficeTheaterId] = CanEqual.derived
}
