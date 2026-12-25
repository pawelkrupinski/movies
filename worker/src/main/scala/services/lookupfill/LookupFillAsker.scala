package services.lookupfill

import clients.TmdbClient
import services.identity.measures.TmdbFilmRecordWire.{Answer, given}
import services.identity.vocabulary.Question

/** What one fill round asks through, over its budget ([[LookupFillChain.over]]): its TMDB client (what the renewals ask again) and
 *  its lookups. */
final case class LookupFillAsker(tmdb: TmdbClient, lookups: TmdbIdentityLookups) {
  /** An aged question asked again, its answer dropped: a read that fails says nothing, and is asked next time. */
  def askAgain(question: Question): Unit = question match {
    case Question.Candidate(query) => val _ = lookups.candidates(query)
    case Question.FilmRecord(id)   => LookupFill.quietly(tmdb.filmAnswers[Answer](id))
    case Question.Person(id)       => LookupFill.quietly(tmdb.personDirectorCredits(id))
    case _                         => ()
  }
}
