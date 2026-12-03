package services.identity.agreement

import scala.collection.mutable

import services.identity.vocabulary.{Dependency, Question, VoterFamily}

/** The evidence against a film the MODEL took, read now ([[Correction]]): the relay its listings bill
 *  ([[RelayCorrection]]), else the venue posters ([[PosterCorrection]]) and — once one questions the take — the venues'
 *  programmes on `listedOn`'s site ([[ProgrammeCorrection]]) and the families ([[FamilyCorrection]]), every film they
 *  name by its TMDB record ([[CorrectionRecords]]). Decided in rounds over what a reading holds ([[HeldAnswers]]): TMDB's
 *  and the venues' lookups, the posters, the listings site's programmes, the families' verdicts, TMDB's finds, the
 *  question memory's say and the cluster's candidates, each a key read of `source` ([[CorrectionKeySource]]) once; what
 *  it read noted in the receipt [[AgreementCorrections]] files it with. Each part reads over the reading's records. */
private[agreement] final class CorrectionReading(evidence: AgreementEvidence, candidates: AgreementCandidates, listedOn: Option[VoterFamily]) {
  /** Where a reading's keys are read. */
  private val source = new CorrectionKeySource(evidence, candidates)

  /** The evidence against the take `model` of the cluster `digested` read afresh ([[correctionOf]]), decided in rounds,
   *  each key read of its source once ([[KeySource.read]]), over the families the apply holds. */
  def read(model: Int, digested: AgreementEvidence.Cluster): CorrectionKeys.Read = {
    val families = source.families
    HeldAnswers.rounds(KeySource.read(source))(correctionOf(_, model, digested, families))._1
  }

  /** The evidence against the take `model` of the cluster `digested`: the venue posters and — once one names another
   *  film — the venues' programmes and the `families`. A part still waiting on an answer decides nothing yet, but a part
   *  known may: a programme's contradiction withdraws the take while the families wait. With what it waits on, and its
   *  receipt: a function of what `held` holds ([[CorrectionRecords]]). */
  def correctionOf(held: HeldAnswers, model: Int, digested: AgreementEvidence.Cluster, families: Seq[VoterFamily]): CorrectionKeys.Read = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val records = new CorrectionRecords(held, evidence.hasTmdb, receipt)
    val reads   = mutable.Map.empty[Dependency, Long]
    val asked   = mutable.Set.empty[Question]
    // a search or a record TMDB has not answered yet decides nothing: the correction is read again, not kept as final —
    // kept, a take decided while the model's own record or its candidates' searches were gaps stood uncorrected until its
    // listings moved or a deploy read it again (UK Chichester's "The Ties That Bind Us", identity-slice --drift on 573)
    val outcome =
      if (!records.known(model)) None
      else new RelayCorrection(records).against(digested, model, asked).orElse(againstTake(digested, model, records, families, reads, asked))
    // asked on every pass, the attempted ones too; waiting only on what was not attempted yet (the settle rule)
    val waits = Option.when(asked.nonEmpty)(asked.toSet)
    // in the receipt: what it read, and each question asked, read again when its answer is filed
    val noted = receipt ++= reads ++= asked.iterator.map(question => Dependency.Asked(question) -> 0L)
    Noted((StoredCorrection(outcome.flatMap(_.film), outcome.map(_.line), !records.allTried(asked) || records.blind), waits),
      reads = noted.toMap)
  }

  /** What the evidence against the take `model` decides ([[Correction.decide]]): (a) a venue poster matching another
   *  candidate, (e) the venues' programmes and (b) the families — the last two asked only of a take a poster questions. */
  private def againstTake(digested: AgreementEvidence.Cluster, model: Int, records: CorrectionRecords, families: Seq[VoterFamily],
                          reads: mutable.Map[Dependency, Long], asked: mutable.Set[Question]): Option[Correction.Outcome] = {
    val (vetoed, questioned) = new PosterCorrection(records).against(digested, model, reads, asked)
    val programme = new ProgrammeCorrection(records).listed(digested, model, listedOn.filter(families.contains), questioned, reads, asked)
    new FamilyCorrection(records).decided(digested, model, families, listedOn, FamilyCorrection.Evidence(vetoed, questioned, programme), reads, asked)
  }
}
