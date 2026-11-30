package services.identity

import models.{Cinema, CinemaMovie}
import services.evidence.LatestTitleYear
import services.movies.{CinemaSlotBuilder, ScreeningTokens, VenuePageFacts}
import services.titles.TitleNormalizer

/** [[VenueSlots.FromArchive]] per projection, under the latest year a title may name as that projection read it once
 *  (CLAUDE.md, "Read once"): the archive's slot source keeps no year across projections. */
final class ArchiveSlotSources(normalizer: TitleNormalizer, slots: CinemaSlotBuilder, tokens: ScreeningTokens,
                               rows: Set[Cinema] => Map[Cinema, Seq[CinemaMovie]], pages: VenuePageFacts) extends VenueSlotSources {
  def at(latestYear: LatestTitleYear): VenueSlotSource = new VenueSlots.FromArchive(normalizer, slots, tokens, rows, pages)(using latestYear)
}
