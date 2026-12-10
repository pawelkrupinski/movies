package tools

import models.{ListingKey, UkRoster}
import services.identity.measures.Listing
import services.identity.vocabulary.ScreeningDays

/** A listing as Regal Stowmarket's Savoy site gives it: a page a title, two and a half hours, nobody credited. */
object RegalStowmarketListing {
  def apply(title: String, screenings: ScreeningDays = ScreeningDays.None): Listing = {
    val page = s"https://regalstowmarket.co.uk/RegalStowmarket.dll/WhatsOn?f=${title.hashCode.abs}"
    Listing(UkRoster("RegalStowmarket"), ListingKey.Native("Regal Stowmarket", page, title), title, title, title, None, Nil, Some(150), Some(page), None,
      screenings = screenings)
  }
}
