package integration

import services.agreementasks.PosterAnswerStore
import services.identity.vocabulary.Question
import tools.CatalogueFill

/** The agreement stage's questions no film-database family answers: the posters it compares and the catalogue pages it reads. */
object PicturesAndPages {
  def wanted(questions: Set[Question]): Boolean = questions.exists { case Question.Poster(_) | Question.Catalogue(_) => true; case _ => false }

  /** Those of `questions` asked of `posters` and `catalogue`, the answers filed. */
  def file(questions: Set[Question], posters: CachedPosters, posterStore: PosterAnswerStore, catalogue: CatalogueFill): Unit = {
    posters.file(posterStore, questions.toSeq.collect { case Question.Poster(poster) => poster })
    catalogue.file(questions.collect { case Question.Catalogue(page) => page })
  }
}
