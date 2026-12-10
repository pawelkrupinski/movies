package services.identity.agreement

import models.{KinoMuza, KinoPalacowe, ListingKey, Multikino}
import services.identity.{FilmTable, ModelResolution}
import services.identity.measures.{Film, Listing, Resolution, ResolverDecision}
import services.identity.vocabulary.VoterFamily

/** The film "Seventeen World Tour (New_)" of `year`, held by IMDb alone, and three venues billing it as "SEVENTEEN World Tour 'NEW_'":
 *  an unmatched cluster the model took as nothing, which the fill rule `venues.current` may take. */
final class SeventeenTour(year: Int = 2026) {
  val tour: Film = Film("Seventeen World Tour (New_)", None, Nil, Some(year), None, None, None, None)
  val families: Map[VoterFamily, FamilyAnswers] =
    Map[VoterFamily, FamilyAnswers](VoterFamily.Imdb -> new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt46658626" -> SourceRecord(tour, Map("imdb" -> "tt46658626"))))) ++
      HeldFamilyAnswers.silentIn(VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes)
  val listings: Seq[Listing] = Seq(KinoMuza, Multikino, KinoPalacowe).map(FilmTable.listing(_, "SEVENTEEN World Tour 'NEW_'"))
  val model: Resolution = ModelResolution.of(ResolverDecision(listings.map(_.key), None, 0.2, ResolverDecision.Basis.BelowThreshold, Nil)())
  val byKey: Map[ListingKey, Listing] = listings.map(l => l.key -> l).toMap
}
