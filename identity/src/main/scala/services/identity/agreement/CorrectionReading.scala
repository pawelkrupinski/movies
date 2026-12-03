package services.identity.agreement

import scala.collection.mutable

import services.identity.vocabulary.{Dependency, Question, VoterFamily}

/** The evidence against a film the MODEL took, read now ([[Correction]]): the relay its listings bill
 *  ([[RelayCorrection]]), else the venue posters ([[PosterCorrection]]) and — once one questions the take — the venues'
 *  programmes on `listedOn`'s site ([[ProgrammeCorrection]]) and the families ([[FamilyCorrection]]), every film they name by its TMDB record
 *  ([[CorrectionRecords]]). Read through `evidence` ([[AgreementEvidence]]) and the cluster's `candidates`, TMDB's
 *  records and searches and the cluster's candidates over what a reading holds ([[HeldAnswers]]); what it read noted in
 *  the receipt [[AgreementCorrections]] files it with. */
private[agreement] final class CorrectionReading(evidence: AgreementEvidence, candidates: AgreementCandidates, listedOn: Option[VoterFamily]) {
  import evidence.tried

  private val relays     = new RelayCorrection(candidates)
  private val posters    = new PosterCorrection(evidence, candidates)
  private val programmes = new ProgrammeCorrection(evidence, listedOn)
  private val families   = new FamilyCorrection(evidence, listedOn)

  /** Where a reading's keys are read: TMDB's and the venues' lookups, and the cluster's candidates. */
  private val source = new CorrectionKeySource(evidence, candidates)

  /** The evidence against the take `model` of the cluster `digested` read afresh ([[correctionOf]]), decided in rounds
   *  over TMDB's and the venues' lookups and the cluster's candidates as keys, each read of its source once
   *  ([[KeySource.read]]). */
  def read(model: Int, digested: AgreementEvidence.Cluster): CorrectionKeys.Read =
    HeldAnswers.rounds(KeySource.read(source))(correctionOf(_, model, digested))._1

  /** The evidence against the take `model` of the cluster `digested`: the venue posters and — once one names another
   *  film — the venues' programmes and the families. A part still waiting on an answer decides nothing yet, but a part
   *  known may: a programme's contradiction withdraws the take while the families wait. With what it waits on, and its
   *  receipt: a function of what `held` holds ([[CorrectionRecords]]), what else it reads read as the apply holds it. */
  def correctionOf(held: HeldAnswers, model: Int, digested: AgreementEvidence.Cluster): CorrectionKeys.Read = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val records = new CorrectionRecords(held, evidence.hasTmdb, receipt)
    val reads   = mutable.Map.empty[Dependency, Long]
    val asked   = mutable.Set.empty[Question]
    // a search or a record TMDB has not answered yet decides nothing: the correction is read again, not kept as final —
    // kept, a take decided while the model's own record or its candidates' searches were gaps stood uncorrected until its
    // listings moved or a deploy read it again (UK Chichester's "The Ties That Bind Us", identity-slice --drift on 573)
    val outcome =
      if (!records.known(model)) None
      else relays.against(digested, model, records, asked).orElse(againstTake(digested, model, records, reads, asked))
    // asked on every pass, the attempted ones too; waiting only on what was not attempted yet (the settle rule)
    val waits = Option.when(asked.nonEmpty)(asked.toSet)
    // in the receipt: what it read, and each question asked, read again when its answer is filed
    val noted = receipt ++= reads ++= asked.iterator.map(question => Dependency.Asked(question) -> 0L)
    Noted((StoredCorrection(outcome.flatMap(_.film), outcome.map(_.line), asked.exists(question => !tried(question)) || records.blind), waits),
      reads = noted.toMap)
  }

  /** What the evidence against the take `model` decides ([[Correction.decide]]): (a) a venue poster matching another
   *  candidate, (e) the venues' programmes and (b) the families — the last two asked only of a take a poster questions. */
  private def againstTake(digested: AgreementEvidence.Cluster, model: Int, records: CorrectionRecords,
                          reads: mutable.Map[Dependency, Long], asked: mutable.Set[Question]): Option[Correction.Outcome] = {
    val (vetoed, questioned) = posters.against(digested, model, records, reads, asked)
    val programme = programmes.listed(digested, model, records, questioned, reads, asked)
    families.decided(digested, model, records, vetoed, questioned, programme, reads, asked)
  }
}
