package services.identity

import models.{Cinema, ListingKey}
import services.identity.measures.Listing

/** A listing stating its title and nothing more. */
object PublishedListing {
  def apply(title: String, venue: Cinema): Listing =
    Listing(venue, ListingKey.Published(venue.displayName, title, None, Nil), title, title, title, None, Nil, None, None, None)
}
