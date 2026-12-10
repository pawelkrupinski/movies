package services.identity

import models.{Cinema, ListingKey, Source, SourceData}

/**
 * Where a projection's venue slots come from: each venue's rows, read again by the listing key each is published under,
 * a digest of the detail pages its listings publish, and a film's slots at a venue built from those rows over the films
 * the projection's index stored. Drafting builds its lean slots from it ([[LeanVenueSlots]]) and the write completes a
 * draft from it ([[ProjectionDraft.complete]]): handed in from the composition root ([[VenueSlots.FromArchive]]), never
 * held by the draft, which is data.
 */
trait VenueSlotSource {
  /** `cinemas`' rows now, each venue's by the listing key each row is published under, with what their pages state: the
   *  read. */
  private[identity] def rowsOf(cinemas: Set[Cinema]): Map[Cinema, VenueSlots.VenueRows]
  /** `cinema`'s slots on the film of `keys` from its `rows`, over the films `index` stored: built from what was read. */
  private[identity] def build(index: ProjectionIndex, cinema: Cinema, keys: Seq[ListingKey],
                              rows: VenueSlots.VenueRows): Seq[(Source, SourceData)]
  /** A digest of the detail pages the listings `keys` publish at `cinema`: a venue's slots are built from them beside its
   *  rows, so a page that moved is a change. */
  private[identity] def pagesDigest(cinema: Cinema, keys: Seq[ListingKey]): Int
}

object VenueSlotSource {
  /** How many venues' rows a projection reads at once ([[VenueSlotSource.rowsOf]]) to build their slots: a batch's rows
   *  are let go before the next. */
  private[identity] val RowBatch = 200
}

/** The [[VenueSlotSource]] of one projection, under the latest year a title may name as that projection read it once
 *  (CLAUDE.md, "Read once"): no slot source keeps a year across projections. */
trait VenueSlotSources {
  def at(latestYear: services.evidence.LatestTitleYear): VenueSlotSource
}
