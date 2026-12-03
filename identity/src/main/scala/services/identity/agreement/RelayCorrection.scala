package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Evidence, Film, Listing, ListingShape}
import services.identity.vocabulary.Question

/** The RELAY evidence against a film the MODEL took ([[CorrectionReading]]): a relay screening years after its record's
 *  broadcast, superseded by a newer record of its title, is no production the take can be; a stage work billed on the
 *  day one record of it was broadcast is that record ([[Broadcast]]). Read over what the reading holds, by its `records`
 *  ([[CorrectionRecords]]): TMDB's records and their days, the venues' pages and the question memory's say. */
private[agreement] object RelayCorrection {

  /** The take `model` withdrawn or switched by the relay its listings bill, if they bill one: superseded, else relayed. */
  def against(digested: AgreementEvidence.Cluster, model: Int, records: CorrectionRecords, asked: mutable.Set[Question]): Option[Correction.Outcome] =
    records.record(model).flatMap(film => superseded(digested.listings, model, film, records).orElse(relayed(digested, model, film, records, asked)))

  /** A relay screening years after its record's broadcast, months after a newer record of its title: no production the
   *  take `model` (its record `film`) can be, whatever else is read. */
  private def superseded(listings: Seq[Listing], model: Int, film: Film, records: CorrectionRecords): Option[Correction.Outcome] =
    // its listings measured as they bill it, no venue page read
    Broadcast.superseded(listings, listing => Evidence.of(listing, None).measured, film, {
      val others = records.titledFilms(listings).filter(_ != model)
      records.hold(others)
      others.flatMap(id => records.named(id).map(id -> _))
    })
      .map(why => Correction.Outcome(None, s"withdrawn ${records.title(model)} — relay: $why"))

  /** A listing billing a stage work on the day one record of it was broadcast is that record ([[Broadcast.take]]): a
   *  model take of a screen adaptation yields to it, as an agreed one does (PL Kino Amok's bare "Manon" on the Met's
   *  day) — a house's production taken is the model's reading of the relay, never corrected here. */
  private def relayed(digested: AgreementEvidence.Cluster, model: Int, film: Film, records: CorrectionRecords,
                      asked: mutable.Set[Question]): Option[Correction.Outcome] = {
    val listings = digested.listings
    Option.when(listings.exists(ListingShape.stagesAWork) && !Broadcast.billsAProduction(film.title)) {
      val reached = (model +: records.candidatesOf(digested)).distinct
      records.hold(reached)
      val known = reached.flatMap(id => records.named(id).map(id -> _))
      // a correction reads no film database's productions; a record of the billed work stored with its year alone is read
      // again before the day decides, as the stage's own take reads it (UK Theatr Gwaun Fishguard's bare "Romeo and
      // Juliet" on the RBO relay's day stood as Zeffirelli's film while the relay's record held only 2027)
      records.tmdb.flatMap { tmdb =>
        // a record of the billed work dated by its year alone: its day read again, not attempted yet ([[AgreementCandidates.waitsOn]])
        val undated = (film: Int) => tmdb.dayOf(film).isAwaited && !records.attempted(Question.Record(film))
        val measured = (listing: Listing) => Evidence.of(listing, records.pageOf(listings)(listing)).measured
        Broadcast.take(listings, measured, known)(undated).left.map(asked ++= _.map(Question.Record(_))).toOption.flatten
      }
    }.flatten.filter(_.film != model).map(taken => Correction.Outcome(Some(taken.film), s"corrected from ${records.title(model)} — ${taken.line}"))
  }
}
