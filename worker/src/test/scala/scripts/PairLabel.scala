package scripts

/** What a calibration or unified-fit pair is known to be: one film, two films, or not labelled. The fits count the two
 *  labelled cases as the class a statistic reads (see [[observed]]); the unlabelled pair is in none. */
enum PairLabel {
  case Same, Different, Unlabelled

  /** `f` of the class a statistic counts (true: one film), where the pair is labelled. */
  def observed[A](f: Boolean => A): Option[A] = this match {
    case PairLabel.Same       => Some(f(true))
    case PairLabel.Different  => Some(f(false))
    case PairLabel.Unlabelled => None
  }
}

object PairLabel {
  def of(sameFilm: Boolean): PairLabel = if sameFilm then Same else Different

  /** The label of the first of `evidence` that holds, else unlabelled. */
  def ofEvidence[A](evidence: Option[A])(sameFilm: A => Boolean): PairLabel = evidence.fold(Unlabelled)(e => of(sameFilm(e)))
}
