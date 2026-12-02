package services.identity.agreement

import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, Dependency, Memo, Question}

/** One question of a cluster's VERDICT as it is decided in rounds ([[HeldAnswers]], [[ClusterVerdicts.decided]]): read of
 *  the cluster's [[VerdictSource]] by the orchestrator once, the round it is first met in. Besides the answers, a key may
 *  be a reading the stage makes of them as a whole -- the index's check of a kept verdict's receipt ([[ReceiptKeys]]),
 *  the families' verdicts, the families asked inline ([[ResolveKeys]]) -- made once however many rounds the decision
 *  takes, so no round asks inline or checks a receipt twice. */
private[agreement] sealed trait VerdictKey[A] extends HeldAnswers.Key[A] { def readFrom(source: VerdictSource): A }

/** What a reading came to (`value`), with the questions it found gaps (`asked`) and the receipt it noted (`reads`). */
private[agreement] final case class Noted[+A](value: A, asked: Set[Question] = Set.empty, reads: Map[Dependency, Long] = Map.empty)

/** The keys of a verdict kept for the cluster: its receipt as the index checks it, and the questions it leaves open. */
private[agreement] object ReceiptKeys {
  /** Is the kept verdict clean by the index ([[VerdictIndex.clean]]), and did the index read any of its answers again? */
  final case class Cleaned(clean: Boolean, reread: Boolean)

  /** The kept verdict's check by the index: [[Cleaned]]. */
  case object Clean extends VerdictKey[Cleaned] { def readFrom(source: VerdictSource): Cleaned = source.clean }
  /** The kept verdict read again whole, at the full validation's turn ([[VerdictIndex.verified]]). */
  case object Verified extends VerdictKey[Memo.Validation] { def readFrom(source: VerdictSource): Memo.Validation = source.verified }
  /** Does the kept verdict stand on what it read, each read as it reads now ([[VerdictIndex.stands]])? */
  case object Stands extends VerdictKey[Boolean] { def readFrom(source: VerdictSource): Boolean = source.stands }
  /** The stale answers among the kept verdict's reads, as the questions to ask again. */
  case object Stale extends VerdictKey[Set[Question]] { def readFrom(source: VerdictSource): Set[Question] = source.stale }
  /** The questions the found verdict's families never answered ([[ClusterVerdicts.unreached]]). */
  case object Unreached extends VerdictKey[Set[Question]] { def readFrom(source: VerdictSource): Set[Question] = source.unreached }
}

/** The keys of a cluster's verdict decided again: whether its wait is due, and the families' answers it is resolved over. */
private[agreement] object ResolveKeys {
  /** Has each of `gaps` been answered since ([[AgreementEvidence.answered]])? */
  final case class AllAnswered(gaps: Set[Question]) extends VerdictKey[Boolean] {
    def readFrom(source: VerdictSource): Boolean = source.answered(gaps)
  }
  /** Has each of `gaps` been attempted ([[AgreementEvidence.tried]])? */
  final case class AllTried(gaps: Set[Question]) extends VerdictKey[Boolean] {
    def readFrom(source: VerdictSource): Boolean = source.tried(gaps)
  }
  /** Is the cluster met in this shape for the first time ([[ClusterVerdicts.newCluster]])? */
  case object NewShape extends VerdictKey[Boolean] { def readFrom(source: VerdictSource): Boolean = source.newShape }
  /** Every family's verdict on the cluster's listings ([[AgreementEvidence.verdictsOf]]). */
  case object Families extends VerdictKey[Noted[Seq[Answer[FamilyVerdict]]]] {
    def readFrom(source: VerdictSource): Noted[Seq[Answer[FamilyVerdict]]] = source.families
  }
  /** The families' verdicts once those `first` waits on were asked inline ([[InlineAsker.askedInline]]). */
  final case class FamiliesAskedInline(first: Noted[Seq[Answer[FamilyVerdict]]]) extends VerdictKey[Noted[Seq[Answer[FamilyVerdict]]]] {
    def readFrom(source: VerdictSource): Noted[Seq[Answer[FamilyVerdict]]] = source.askedInline(first)
  }
  /** What the year read by digests to now. */
  case object Year extends VerdictKey[Option[Long]] { def readFrom(source: VerdictSource): Option[Long] = source.year }
  /** The cluster's listings with what their venues' pages state ([[AgreementEvidence.asStated]]). */
  case object Stated extends VerdictKey[Seq[Listing]] { def readFrom(source: VerdictSource): Seq[Listing] = source.stated }
  /** TMDB's own vote on the no-match, its record read as the verdict's receipt notes it ([[VerdictSource.vote]]). */
  case object Vote extends VerdictKey[Noted[Option[SourceRecord]]] { def readFrom(source: VerdictSource): Noted[Option[SourceRecord]] = source.vote }
  /** The fill over the families' `known` verdicts, the listings as `stated`, in `year` ([[AgreementTakes.filledOf]]). */
  final case class Fill(known: Seq[FamilyVerdict], stated: Seq[Listing], year: Int) extends VerdictKey[Noted[Answer[Option[StoredFill]]]] {
    def readFrom(source: VerdictSource): Noted[Answer[Option[StoredFill]]] = source.fill(known, stated, year)
  }
}
