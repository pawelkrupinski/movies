package services.identity

import models.{KinoApollo, KinoMuza}
import services.identity.measures.Listing
import services.identity.vocabulary.CatalogueId

/** Two films called "Eternity" beside each other on one programme: Freyne's of 2025 and Meures' of 2026. */
object Eternities {
  import FilmTable.{F, listing}

  val films: Seq[F] = Seq(F(1259102, "Eternity", 2025, "David Freyne", 114, 20.0), F(1769681, "Eternity", 2026, "Susanne Regina Meures", 90, 0.4))

  /** Meures' film as two venues bill it, one by its own page and one by a feed's link. */
  val ofMeures: Seq[Listing] = Seq(
    listing(KinoApollo, "Eternity", Some(2026), Some("Susanne Regina Meures"), Some(90)).copy(page = Some("https://www.kinoheld.de/film/eternity-2026")),
    listing(KinoMuza, "Eternity", Some(2026), Some("Susanne Regina Meures"), Some(90)).copy(catalogueIds = Seq(CatalogueId("webedia", "1000052001"))))
}
