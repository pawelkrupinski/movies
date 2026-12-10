package services.identity.agreement

import models.{ImdbId, TmdbId}
import services.identity.measures.Film
import services.identity.vocabulary.{CatalogueHit, CatalogueId}

/** "Fantasy" (2025) as Webedia numbers it, Wikidata maps that number and Wikidata's item holds it. */
object FantasyCatalogue {
  val id: CatalogueId    = CatalogueId("webedia", "325279")
  val hit: CatalogueHit  = CatalogueHit(Some("Q135441923"), Some(TmdbId(1318829)), Some(ImdbId("tt36112899")), "Wikidata P1265")
  val item: SourceRecord = SourceRecord(Film("Fantasy", None, Nil, Some(2025), None, Some(Seq("Kukla Kesting")), None),
    Map("wikidata" -> "Q135441923", "tmdb" -> "1318829", "imdb" -> "tt36112899"))
}
