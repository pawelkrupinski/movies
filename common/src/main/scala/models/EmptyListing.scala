package models

/** What an EMPTY listing means (a cinema scraper's `emptyListing`). */
enum EmptyListing derives CanEqual {
  /** Nothing vouches for it: as likely a parser that stopped matching as a venue with nothing on. */
  case Unvouched
  /** The venue's own source parsed and says it has no schedule. */
  case NoScheduleListed
}

object EmptyListing {
  /** The source said so only when every listing composed did. */
  def of(listings: Seq[EmptyListing]): EmptyListing =
    if listings.forall(_ == NoScheduleListed) then NoScheduleListed else Unvouched
}
