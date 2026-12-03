package services.identity.agreement

import scala.collection.mutable

import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}

/** The venues' PROGRAMMES as evidence against a film the MODEL took ([[CorrectionReading]], [[Correction.Filmweb]]):
 *  the record their own programmes on the pass's listings site list under the take's title on its days
 *  ([[VenueListings]]), where it is another film than the take's and its facts contradict the take's record
 *  (the reading's [[CorrectionRecords.contradicts]]). Read through `listedOn`'s answers as the apply holds them ([[AgreementSnapshot.programmes]]),
 *  each noted in the correction's receipt. */
private[agreement] final class ProgrammeCorrection(evidence: AgreementEvidence, listedOn: Option[VoterFamily]) {

  /** The record the venues' programmes list against the take `model` — asked only of a take a poster `questioned`: a
   *  few venues' a day. */
  def listed(digested: AgreementEvidence.Cluster, model: Int, records: CorrectionRecords, questioned: Boolean,
             reads: mutable.Map[Dependency, Long], asked: mutable.Set[Question]): Option[SourceRecord] =
    records.source(model).flatMap { modelRecord =>
      val listed = evidence.answers.programmes(listedOn).filter(_ => questioned).fold[Answer[Option[SourceRecord]]](Answer.Known(None))(answers =>
        FamilyKeys.decided(AgreementEvidence.recording(answers, asked, reads))(VenueListings.listed(digested.listings, _)))
      listed.answered.flatten.filter(record => !SameFilm.sameFilm(record, modelRecord) && records.contradicts(record, model))
    }
}
