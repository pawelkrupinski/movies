package services.cinemas.common

import models.Cinema

/** How one landed listing came out on completeness, and why not, when not. */
enum ListingCompleteness(val label: String) derives CanEqual {
  case Complete extends ListingCompleteness("complete")
  /** A page the scrape read failed ([[ListingReads]]). */
  case PageFailed extends ListingCompleteness("page_failed")
  /** The scraper's own structure says it is short: a chunked run reduced with a chunk
   *  missing, or with a read inside a chunk or the plan that failed. */
  case ChunkIncomplete extends ListingCompleteness("chunk_incomplete")
}

object ListingCompleteness {
  /** The reasons a listing is incomplete — the closed `reason` label set. */
  val Reasons: Seq[ListingCompleteness] = Seq(PageFailed, ChunkIncomplete)

  def of(structure: ListingStructure, readsComplete: Boolean): ListingCompleteness =
    if structure == ListingStructure.Partial then ChunkIncomplete else if !readsComplete then PageFailed else Complete
}

/** Whether a scraper's own structure vouches for the listing its `fetch()` returned being the venue's whole listing
 *  ([[CinemaScraper.listingStructure]]). */
enum ListingStructure derives CanEqual {
  case Whole
  /** A chunked run reduced with a chunk missing, or with a read inside a chunk or the plan that failed. */
  case Partial
}

object ListingStructure {
  /** [[Whole]] when `whole`, else [[Partial]]. */
  def wholeWhen(whole: Boolean): ListingStructure = if whole then Whole else Partial
  /** Whole only when every listing composed is. */
  def of(listings: Seq[ListingStructure]): ListingStructure = wholeWhen(listings.forall(_ == Whole))
}

/** Told the completeness of every listing the runner lands, venue by venue — what keeps a
 *  venue that is ALWAYS incomplete (whose stopped films are therefore never pruned) visible. */
trait ListingCompletenessRecorder {
  def landed(cinema: Cinema, completeness: ListingCompleteness): Unit
}

object ListingCompletenessRecorder {
  val none: ListingCompletenessRecorder = (_, _) => ()
}
