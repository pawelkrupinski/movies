package services.cinemas.pl

/** The origin of one venue's iKsoris ticketing site (`https://kinoplon.pl`) —
 *  SoftCOM Wrocław's white-label platform. An install serves its booking page
 *  ([[IksorisBookingClient]]), its day-by-day repertoire ([[IksorisRepertoireClient]]),
 *  or both; which one a venue has is per install, so each client reads its own. */
opaque type IksorisOrigin = String
object IksorisOrigin { def apply(value: String): IksorisOrigin = value; extension (x: IksorisOrigin) def value: String = x; given CanEqual[IksorisOrigin, IksorisOrigin] = CanEqual.derived }
