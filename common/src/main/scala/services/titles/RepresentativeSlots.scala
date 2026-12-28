package services.titles

import models.{Cinema, MovieRecord, MovieRecordMerge, SourceData}

/** A record's ONE representative slot per venue (`services.evidence.CinemaSlotReadings`' `cinemaData`): a venue listing
 *  the film several ways is represented by its least-decorated listing ([[leastDecorated]]). Title logic, so here and
 *  not on [[MovieRecord]]; `latestYear`, the latest year a title may name, tells a sequel's number from a year in the
 *  decoration test ("Odyssey 2027"). */
object RepresentativeSlots {

  def of(record: MovieRecord, latestYear: Int): Map[Cinema, SourceData] = {
    val byVenue = record.cinemaShowings.groupMap(_._1)(_._2)
    val singles = byVenue.collect { case (cinema, Seq(only)) => cinema -> only }
    if singles.sizeIs == byVenue.size then singles
    else {
      val venuesPerSpelling = byVenue.valuesIterator
        .flatMap(_.flatMap(_.title).map(TitleContainment.tokens).distinct)
        .toSeq.groupMapReduce(identity)(_ => 1)(_ + _)
      byVenue.view.mapValues(leastDecorated(_, venuesPerSpelling, latestYear)).toMap
    }
  }

  /** Of one venue's slots, the least-decorated listing: a spelling that does not
   *  decorate another of the venue's titles (`TitleContainment` — a banner on either
   *  edge), then the spelling most venues share (catches a banner on BOTH edges, and
   *  picks between equally bare translations), then the fewest words, then the words
   *  themselves. Structural rather than rule-driven, so it needs no country's
   *  normalizer. Several slots carrying that one spelling are one listing and settle
   *  field by field (`MovieRecordMerge.mergeSlots`), so no order picks among them. */
  private def leastDecorated(slots: Seq[SourceData], venuesPerSpelling: Map[Seq[String], Int], latestYear: Int): SourceData = {
    val spelled = slots.map(sd => sd -> TitleContainment.tokens(sd.title.getOrElse("")))
    val best = spelled.map(_._2).distinct.minByOption { tokens =>
      (spelled.exists { case (_, other) => TitleContainment.decorates(other, tokens, latestYear) },
       -venuesPerSpelling.getOrElse(tokens, 0), tokens.length, tokens.mkString(" "))
    }
    spelled.collect { case (sd, tokens) if best.contains(tokens) => sd } match {
      case Seq(only) => only
      case several   => MovieRecordMerge.mergeSlots(several)
    }
  }
}
