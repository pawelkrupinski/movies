package services.identity

import models.ListingKey

/** Listings told apart by a number alone, for a spec about which clusters they form. */
trait NumberedListings {
  protected def l(i: Int): ListingKey = ListingKey.Native("Kino", s"page-$i", s"title $i")
  protected def set(is: Int*): Set[ListingKey] = is.map(l).toSet
}
