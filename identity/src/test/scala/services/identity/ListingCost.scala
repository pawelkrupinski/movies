package services.identity

import models.{CinemaMovie, KinoMuza}
import services.identity.measures.Listing
import services.titles.TitleNormalizer

/** What reading one scraped row into a [[Listing]] allocates. */
object ListingCost {
  def bytes(row: CinemaMovie, normalizer: TitleNormalizer): Long = {
    Listing.of(KinoMuza, row, normalizer)
    tools.ThreadAllocation.of { var i = 0; while i < 200 do { Listing.of(KinoMuza, row, normalizer); i += 1 } }._2 / 200
  }
}
