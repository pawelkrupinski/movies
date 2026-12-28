package services.venuepages

import models.{CacheKey, MovieRecord, Source, SourceData}
import services.evidence.LatestTitleYear
import services.cinemas.common.{DetailEnricher, FilmDetail}
import services.movies.{MovieCache, ScreeningTokens}

/** What a read detail page changes on the film row an `EnrichDetails` task was asked for: the fields the page states
 *  differently from what the rows last took ([[LandedPages]]), merged into the enricher's target slot(s)
 *  ([[DetailTargets]]) — the row-writing half of [[EnrichDetailsWork]], which decides when a page is read. */
class DetailRowLanding(
  cache:           MovieCache,
  // What the rows took of each page, a read measured against it.
  landed:          LandedPages,
  // The country's badge vocabulary, for the detail-page `format` merged below.
  screeningTokens: ScreeningTokens
) {

  /** What venue_pages held of `ref`'s page before a read replaces it: the last read and what the rows took of it. */
  def before(enricher: DetailEnricher, ref: String): LandedPages.Before = landed.before(enricher, ref)

  /** Merge a fetched page into its target slot(s) on the row the task (`payload`) was asked for. */
  def land(payload: Map[String, String], enricher: DetailEnricher, ref: String, before: LandedPages.Before,
           read: FilmDetail, at: java.time.Instant)(using LatestTitleYear): Unit = {
    val detail = landed.asSlotHolds(read)
    val asked  = DetailRowLanding.AskedRow.of(payload)
    // The row the task was asked for, by its stored key; a task queued before the key rode
    // along (one deploy's worth) falls back to the title and year.
    val rowKey  = asked.storedKey.fold(cache.keyOf(asked.title, asked.year))(CacheKey.stored(asked.title, _))
    val prior   = cache.get(rowKey) // the row before the write, read once: the targets' and the retrigger's "before"
    val targets = DetailTargets.of(enricher, prior, cache.normalizer, asked.title, ref)
    val changed = landed.authoritative(before, detail)
    // Merge into the target slot(s), creating one if absent: a chain's network
    // source has no slot from a listing scrape, so it must be added here;
    // a 1:1 cinema's slot already exists, so this preserves its showtimes.
    // Only those slots are written, each from what it held (`putSlotsIfPresent`): a no-op on a row that was
    // re-keyed between enqueue and pickup — and then the page is not landed, so its next read still overrules.
    // Nor is it landed when no slot names the page (`targets` empty): the row is there, but nothing took the
    // read, and recording it as taken would make the change look landed once a slot names the page again.
    if mergeSlots(rowKey, targets, detail, changed) then {
      retriggerChanged(rowKey, prior, at)
      // Landed against what the rows took alone.
      landed.taken(before, read)
    }
  }

  /** Merge the page into the `targets` slots of the row; whether it was there to take them (no slot names the page: no). */
  private def mergeSlots(rowKey: CacheKey, targets: Seq[Source], detail: FilmDetail, changed: FilmDetail): Boolean =
    targets.nonEmpty && cache.putSlotsIfPresent(rowKey, targets)((_, held) =>
      detail.mergeInto(changed.refreshInto(held.getOrElse(SourceData()), screeningTokens), screeningTokens))

  /** A detail page brings facts the rating sites search by (a director, an original title: MergeRetrigger), so what it
   *  changed is asked again, as a merge's is -- Verify scrape recording #26's "Afrykanska Przygoda" was asked of Filmweb
   *  before Cinema City's network page brought "Ben Stassen", missed, and only the next day's pass asked again. The row
   *  is read again here on purpose: after the write, to compare with `prior`, the row before it. */
  private def retriggerChanged(rowKey: CacheKey, prior: Option[MovieRecord], at: java.time.Instant)(using LatestTitleYear): Unit =
    for was <- prior; after <- cache.get(rowKey) do cache.retriggerAfterEnrichment(rowKey, was, after, rowKey, at)
}

object DetailRowLanding {
  /** What the task's payload names of its row: the title and year, and the stored key when it rode along. */
  final case class AskedRow(title: String, year: Option[Int], storedKey: Option[String])

  object AskedRow {
    def of(payload: Map[String, String]): AskedRow = AskedRow(
      title     = payload.getOrElse(EnrichDetailsTasks.TitleKey, ""),
      year      = payload.get(EnrichDetailsTasks.YearKey).filter(_.nonEmpty).flatMap(_.toIntOption),
      storedKey = payload.get(EnrichDetailsTasks.RowKey))
  }
}
