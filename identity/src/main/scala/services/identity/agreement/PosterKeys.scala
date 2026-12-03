package services.identity.agreement

import services.identity.vocabulary.{Answer, PosterAnswers, PosterHash, PosterQuestion, Question}

/** The posters' hashes as a decision reads them in rounds ([[HeldAnswers]]): each a key of the apply's answers
 *  ([[AgreementSnapshot.posters]]), and [[PosterKeys.Held]] them held, beside the question memory's say on each (the
 *  settle rule, [[HeldAnswers.Attempted]]). What a model take's correction's posters read ([[PosterCorrection]]), and a
 *  take's distances ([[AgreementCandidates.lookedPosterDistances]]). */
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
  final case class Film(tmdbId: Int) extends PosterKey[Answer[Seq[PosterHash]]] {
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

  /** The posters' answers `held` (whether one was given up on: [[Unread]], read of `held` itself), and the question
   *  memory's say on each. */
  final class Held(val held: HeldAnswers) {
    def venue(url: String): Answer[Option[PosterHash]]  = held(Venue(url))
    def film(tmdbId: Int): Answer[Seq[PosterHash]]      = held(Film(tmdbId))
    def fresh(question: PosterQuestion): Boolean        = held(Fresh(question))
    /** `question`'s answer read by the settle rule ([[Agreement.settledBy]]): one attempted and not answered fails. */
    def settled[A](question: Question, answer: Answer[A]): Answer[A] =
      Agreement.settledBy(asked => held(HeldAnswers.Attempted(asked)))(question, answer)
  }

  /** The answers to `questions` held a round at once, with what reading each may read beside it: its freshness, and
   *  the question memory's say on it ([[AgreementCandidates.posterRead]]) -- a round, not three. */
  def hold(posters: Held, questions: Seq[PosterQuestion]): Unit =
    posters.held.hold(questions.flatMap(question => Seq(answerKey(question), Fresh(question), HeldAnswers.Attempted(Question.Poster(question)))))
  private def answerKey(question: PosterQuestion): PosterKey[? <: Answer[?]] = question match {
    case PosterQuestion.Venue(url)   => Venue(url)
    case PosterQuestion.Film(tmdbId) => Film(tmdbId)
  }

  /** What `decide` comes to over the posters `answers` hold and the question memory's say (`attempted`), each read once
   *  ([[HeldAnswers.decided]]): one unit of work's posters, read before it decides. */
  private[agreement] def decided[R](answers: AgreementSnapshot, attempted: Question => Boolean)(decide: Held => R): R =
    HeldAnswers.decided[HeldAnswers.Key[?], R] {
      case key: PosterKey[?]                  => key.readFrom(answers)
      case HeldAnswers.Attempted(question)    => attempted(question)
      case other                              => throw new IllegalArgumentException(s"no poster read $other")
    }(held => decide(new Held(held)))
}
