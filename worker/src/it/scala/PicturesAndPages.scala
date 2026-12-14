package integration

import services.agreementasks.PosterAnswerStore
import services.identity.vocabulary.Question
import tools.CatalogueFill

/** The agreement stage's questions no film-database family answers: the posters it compares and the catalogue pages it reads. */
object PicturesAndPages {
  /** Whether `questions` hold a poster, or a catalogue question `catalogue` has not given up on as unreachable. */
  def wanted(questions: Set[Question], catalogue: CatalogueFill): Boolean = {
    val givenUp = catalogue.unreachable
    questions.exists { case Question.Poster(_) => true; case Question.Catalogue(question) => !givenUp(question); case _ => false }
  }

  /** Those of `questions` asked of `posters` and `catalogue`, the answers filed. */
  def file(questions: Set[Question], posters: CachedPosters, posterStore: PosterAnswerStore, catalogue: CatalogueFill): Unit = {
    posters.file(posterStore, questions.toSeq.collect { case Question.Poster(poster) => poster })
    catalogue.file(questions.collect { case Question.Catalogue(page) => page })
  }
}
