package services.identity.agreement

import services.identity.measures.Film
import services.identity.vocabulary.VoterFamily

/** The families agreeing on "Klondike" (2022): IMDb, Wikidata, Filmweb and Rotten Tomatoes each hold its record, which IMDb and Wikidata link by the IMDb id. */
object KlondikeFamilies {
  val klondike: Film = Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None)

  /** All four hold it; Rotten Tomatoes has not answered yet when `rtAnswered` is false. */
  def agreeing(rtAnswered: Boolean = true) = Map(
    VoterFamily.Imdb           -> new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> SourceRecord(klondike, Map("imdb" -> "tt16315948")))),
    VoterFamily.Wiki           -> new HeldFamilyAnswers(VoterFamily.Wiki, Map("Q1" -> SourceRecord(klondike, Map("imdb" -> "tt16315948")))),
    VoterFamily.Filmweb        -> new HeldFamilyAnswers(VoterFamily.Filmweb, Map("880000" -> SourceRecord(klondike))),
    VoterFamily.RottenTomatoes -> new HeldFamilyAnswers(VoterFamily.RottenTomatoes, Map("klondike_2022" -> SourceRecord(klondike)), unanswered = !rtAnswered))
}
