package services.identity.agreement

import models.TmdbId
import services.identity.vocabulary.{Answer, PosterAnswers, PosterHash, PosterQuestion}

/** The posters' hashes as a decision reads them in rounds ([[HeldAnswers]]): each a key of the apply's answers
 *  ([[AgreementSnapshot.posters]]), beside the question memory's say on each (the
 *  settle rule, [[HeldAnswers.Attempted]]), read through a [[PosterReading]]. What a model take's correction's posters read ([[PosterCorrection]]), and a
 *  take's distances ([[TakePosters.takeDistances]]), as [[PosterReading.distances]] reads them. */
object PosterKeys {
  /** One poster answer ([[PosterAnswers]]). */
  sealed trait PosterKey[A] extends HeldAnswers.SnapshotKey[A] {
    def readFrom(posters: PosterAnswers): A
    private[agreement] final def readFrom(answers: AgreementSnapshot): A = readFrom(answers.posters)
  }
  /** The hash of the image at a venue's poster `url`. */
  final case class Venue(url: String) extends PosterKey[Answer[Option[PosterHash]]] {
    def readFrom(posters: PosterAnswers): Answer[Option[PosterHash]] = posters.venue(url)
  }
  /** The hashes of TMDB's posters of `tmdbId`. */
  final case class Film(tmdbId: TmdbId) extends PosterKey[Answer[Seq[PosterHash]]] {
    def readFrom(posters: PosterAnswers): Answer[Seq[PosterHash]] = posters.film(tmdbId)
  }
  /** Was `question`'s poster given up on ([[PosterAnswers.unread]])? */
  final case class Unread(question: PosterQuestion) extends PosterKey[Boolean] {
    def readFrom(posters: PosterAnswers): Boolean = posters.unread(question)
  }
  /** Is `question`'s filed answer still fresh ([[PosterAnswers.fresh]])? */
  final case class Fresh(question: PosterQuestion) extends PosterKey[Boolean] {
    def readFrom(posters: PosterAnswers): Boolean = posters.fresh(question)
  }
}
