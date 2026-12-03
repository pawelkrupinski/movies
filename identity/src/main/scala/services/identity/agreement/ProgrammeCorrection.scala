package services.identity.agreement

import scala.collection.mutable

import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}

/** The venues' PROGRAMMES as evidence against a film the MODEL took ([[CorrectionReading]], [[Correction.Filmweb]]):
 *  the record their own programmes on the pass's listings site list under the take's title on its days
 *  ([[VenueListings]]), where it is another film than the take's and its facts contradict the take's record
 *  (the reading's [[CorrectionRecords.contradicts]]). Read over what the reading holds: the listings site's family's
 *  answers as keys of the apply's answers ([[FamilyKeys]]), each read noted in the correction's receipt as a family's
 *  verdict notes it. */
private[agreement] final class ProgrammeCorrection(records: CorrectionRecords) {

  /** The record the venues' programmes on `listedOn`'s site (none where the apply holds no such family) list against the
   *  take `model` — asked only of a take a poster `questioned`: a few venues' a day. */
  def listed(digested: AgreementEvidence.Cluster, model: Int, listedOn: Option[VoterFamily], questioned: Boolean,
             reads: mutable.Map[Dependency, Long], asked: mutable.Set[Question]): Option[SourceRecord] =
    records.source(model).flatMap { modelRecord =>
      val listed = listedOn.filter(_ => questioned).fold[Answer[Option[SourceRecord]]](Answer.Known(None))(programmeOf(digested, records.held, _, reads, asked))
      listed.answered.flatten.filter(record => !SameFilm.sameFilm(record, modelRecord) && records.contradicts(record, model))
    }

  /** The film `family`'s programmes of `digested`'s venues list ([[VenueListings.listed]]), over what `held` holds: the
   *  venues' programmes in one round, then the records their showings on the listings' days name in another -- what
   *  the listing reads is a function of those -- and what it read noted ([[FamilyVerdicts.notedAs]]), each answer's
   *  freshness held in one more. */
  private def programmeOf(digested: AgreementEvidence.Cluster, held: HeldAnswers, family: VoterFamily, reads: mutable.Map[Dependency, Long],
                          asked: mutable.Set[Question]): Answer[Option[SourceRecord]] = {
    val listings = digested.listings
    held.hold(listings.map(listing => FamilyKeys.Programme(family, listing.venue)))
    held.hold(listings.flatMap { listing =>
      held(FamilyKeys.Programme(family, listing.venue)).answered.getOrElse(Nil)
        .filter(_.days.days.exists(listing.screenings.contains)).map(showing => FamilyKeys.Record(family, showing.film))
    })
    // what the listing reads, exactly: decided over the answers `held` holds, each read noted once
    val (listed, read) = HeldAnswers.rounds[FamilyKeys.FamilyKey[?], Answer[Option[SourceRecord]]](_.map(held(_)))(
      inner => VenueListings.listed(listings, new FamilyKeys.Held(family, inner)))
    val answers = read.toSeq.collect { case (key: FamilyKeys.AnswerKey[?], answer: Answer[?]) => key -> answer }
    held.hold(answers.collect { case (key, answer) if answer != Answer.Unknown => FamilyKeys.Fresh(family, key.question) })
    answers.foreach { case (key, answer) =>
      FamilyVerdicts.notedAs(family, key.question, Dependency.digest(answer),
        answer == Answer.Unknown || !held(FamilyKeys.Fresh(family, key.question)), asked, reads)
    }
    listed
  }
}
