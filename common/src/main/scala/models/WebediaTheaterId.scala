package models

/** A cinema's id on Webedia's showtimes sites (AlloCiné's family: Filmstarts, SensaCine, Boxoffice), e.g. `A0263`: the letter prefix is per country. */
opaque type WebediaTheaterId = String

object WebediaTheaterId {
  def apply(value: String): WebediaTheaterId = value
  extension (id: WebediaTheaterId) def value: String = id
  given CanEqual[WebediaTheaterId, WebediaTheaterId] = CanEqual.derived
  given Ordering[WebediaTheaterId] = Ordering.String
}
