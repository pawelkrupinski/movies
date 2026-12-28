package services.readmodel

import models.{CardId, FilmId, ScreeningId}

import scala.util.Try

import play.api.Logging
import services.evidence.LatestTitleYear

/** THE BOOT HEAL of the read model: every ready row one of whose cards or venues the read model lacks, projected
 *  before the first prune sweep ([[ReadModelSweeper]]) can delete the card it has under an old id. Asks exactly
 *  which rows are short, with no threshold, and projects only those whole; a row whose venues the read model
 *  serves under another city is a re-file, not a lost write, and is counted apart.
 *
 *  Built by the sweeper over the projection it sweeps; the projector runs it between its boot reads. */
private[readmodel] final class ReadModelBootHeal(projection: SweptProjection) extends ContinuingSteps with Logging {
  import ReadModelProjectionMetrics.HealTrigger
  private val movieRepository = projection.movieRepository
  private val reader          = projection.reader
  private val metrics         = projection.metrics

  /** Project, at boot, every ready row one of whose cards is missing — before the
   *  first prune can delete the card it has under an old id.
   *
   *  A row's card id can change under a running read model: the id scheme moved
   *  (2026-09, from `sanitize(title)|resolvedYear` to the row's permanent `FilmId`), or
   *  a database was restored from before that. The scheduled prune then deletes the
   *  old-id cards as orphans, while the change stream re-creates only the rows a
   *  scrape happens to rewrite — so the served site runs short until every venue has
   *  been scraped again. The first version of this check gated a whole-corpus
   *  reproject on a MAJORITY of cards being stale, and the 2026-09-07 rollout came in
   *  under it (509 of 1,156 Polish cards): Poznań served ~10% fewer films for the
   *  better part of an hour. The exact question is cheaper and has no threshold:
   *  which ready rows lack a card under one of their ids? Those are projected whole;
   *  everything else is left to the diffing change-stream path. A row is asked for
   *  EVERY id it projects to — a split row whose plain card survived but whose variant
   *  card did not is still short, and the change stream only revisits it on its next
   *  scrape change. */
  def healMissingCards(study: Option[Seq[BootRow]]): Unit = Try {
    val latestYear = LatestTitleYear.of(projection.clock) // the heal's one read (CLAUDE.md, "Read once")
    given LatestTitleYear = latestYear
    val cardIds = reader.findAllMovieIdsChecked().answered
    val refs    = reader.findAllScreeningRefsChecked().answered
    val (missing, complete) = findMissingAtBoot(study, cardIds, refs)
    if cardIds.isEmpty then logger.warn("read model: the card ids could not be read at boot — nothing healed; the prune sweep retries.")
    // Each row guarded, as in the sweep: one failed write must not leave every later row unhealed.
    val projected = missing.flatMap { row =>
      continuing(s"read model: healing ${row.id} at boot failed")(projection.exclusively(projection.heal(row.id, row.metadataHash, row.absentCards, row.absentVenues)))
        .map(outcome => (row.id.value, outcome, row.refile)) }
    val (lost, refiled) = ReadModelBootHeal.lostAndRefiled(projected)
    reportBootHeals(lost, refiled, complete)
  }.failed.foreach(exception => logger.warn(s"read-model missing-card check failed, skipped: ${exception.getMessage}"))

  /** The ready rows one of whose cards or venues the read model lacks, and whether the source read
   *  was complete. The check reads slots only (ids derive from the slot titles, never from a
   *  showtime); the few rows it names are then read whole, showtimes included. An incomplete card
   *  read heals nothing: "no cards" and "could not read" differ. The boot hydrate's rows when it
   *  handed them over (see [[BootCorpusStudy]]); otherwise a read of its own. */
  private def findMissingAtBoot(study: Option[Seq[BootRow]], cardIds: Option[Seq[CardId]],
                                refs: Option[Seq[ScreeningRef]])(using LatestTitleYear): (Seq[MissingAtBoot], Boolean) = {
    val served  = ReadModelBootHeal.Served(cardIds.fold(Set.empty[CardId])(_.toSet), refs.map(_.map(_._id).toSet),
      // Each (card, venue) the read model serves, whichever city it is filed under: a missing venue row
      // whose card and venue are here under ANOTHER city is a re-file -- a deploy moved the venue's
      // city (2026-10-11: Germany's and the US's town pages, 1,029 and 1,508 rows) -- not a lost write.
      refs.fold(Set.empty[(String, String)])(_.iterator.flatMap(_.venueKey).toSet))
    val missing = scala.collection.mutable.ListBuffer.empty[MissingAtBoot]
    def check(id: models.FilmId, filmIds: Seq[CardId], screeningIds: Seq[ScreeningId], metadataHash: => Int): Unit = {
      projection.recordRowCards(id, filmIds.toSet)
      missing ++= ReadModelBootHeal.missingOf(served, id, filmIds, screeningIds, metadataHash)
    }
    val complete = cardIds.isDefined && study.fold(movieRepository.foreachRecordWithSlots { row =>
      if row.readyToProject then {
        val partition = projection.partition(row)
        check(row.id, partition.filmIds, partition.screeningIds, ReadModelProjection.metadataHash(row))
      }
    }.isComplete) { rows => rows.foreach(row => check(row.id, row.filmIds, row.screeningIds, row.metadataHash)); true }
    (missing.toSeq, complete)
  }

  /** The boot heal's metrics and lines: rows healed of a lost write, and rows whose venues moved city. */
  private def reportBootHeals(healed: Seq[String], refiled: Seq[String], complete: Boolean): Unit = {
    if healed.nonEmpty then {
      metrics.recordHeal(HealTrigger.Boot, healed.size)
      logger.warn(s"read model: projected ${healed.size} ready row(s) missing a card or a venue at boot" +
        (if complete then "" else " (source scan incomplete — the rest heal on their next change)") +
        s": ${ReadModelSweeper.idsForLog(healed)}.")
    }
    if refiled.nonEmpty then {
      metrics.recordHeal(HealTrigger.Refile, refiled.size)
      logger.info(s"read model: projected ${refiled.size} ready row(s) at boot whose venues the read model serves under " +
        s"another city — this code files them elsewhere: ${ReadModelSweeper.idsForLog(refiled)}.")
    }
  }
}

private[readmodel] object ReadModelBootHeal {
  /** What the read model serves: its card ids, its venue ids (`None` when unread), and its (card, venue) pairs under any city. */
  final case class Served(cards: Set[CardId], venues: Option[Set[ScreeningId]], filed: Set[(String, String)])

  /** The row's gap against what is served: the cards and venues it lacks (none, none lacking: no gap) and whether every
   *  venue it lacks is served under another city. `metadataHash` is read only for a row with a gap. */
  def missingOf(served: Served, id: models.FilmId, filmIds: Seq[CardId], screeningIds: Seq[ScreeningId], metadataHash: => Int): Option[MissingAtBoot] = {
    val absentCards  = filmIds.filterNot(served.cards)
    val absentVenues = served.venues.fold(Seq.empty[ScreeningId])(has => screeningIds.filterNot(has))
    Option.when(absentCards.nonEmpty || absentVenues.nonEmpty)(
      MissingAtBoot(id, metadataHash, absentCards, absentVenues, absentCards.isEmpty && absentVenues.forall(refiled(served.filed, filmIds, _))))
  }

  /** The rows a boot heal wrote, as (id, outcome, refile): those lost (a write was missing) and those refiled (a venue
   *  moved city). A row it did not repair is neither. */
  def lostAndRefiled(projected: Seq[(String, HealOutcome, Boolean)]): (Seq[String], Seq[String]) = {
    val (refiledRows, lostRows) = projected.collect { case (id, HealOutcome.Repaired, refile) => (id, refile) }.partition(_._2)
    (lostRows.map(_._1), refiledRows.map(_._1))
  }

  private def refiled(filed: Set[(String, String)], filmIds: Seq[CardId], venue: ScreeningId): Boolean =
    filmIds.filter(card => venue.value.startsWith(card.value + "|")).maxByOption(_.value.length)
      .flatMap(card => ScreeningRef(venue, card).venueKey).exists(filed)
}
