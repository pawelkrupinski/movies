package services.readmodel

import play.api.Logging

/** THE PRUNE of a [[ReadModelSweeper]] sweep whose source scan was COMPLETE: every card no live row projects to,
 *  every screenings row whose film is gone, and the venues a live card holds that its row no longer lists — each
 *  delete guarded on its own, off id-only reads, never payloads. An unread card or screening is never an orphan,
 *  and past the cap no unlisted venue is pruned at all.
 *
 *  Built by the sweeper over the projection it sweeps, and logging under the sweeper's `logger`: a prune reads as
 *  its sweep's, which it is. Each delete holds the projection on its own; a row the change stream applied since the
 *  sweep began (`stirred`) is left to the stream -- the sweep judged it off a scan the stream has overtaken. */
private[readmodel] final class OrphanPrune(projection: SweptProjection, stirred: String => Boolean,
                                           override protected val logger: play.api.Logger)
    extends ContinuingSteps with Logging {
  import ReadModelProjectionMetrics.PruneReason
  private val reader  = projection.reader
  private val metrics = projection.metrics

  /** The destructive half of a sweep whose scan was COMPLETE: prune off id-only
   *  projections — the prune reads ids/filmIds, never payloads. Each delete guarded: a read-model
   *  write THROWS on failure, and one refused delete must not skip every other orphan, the content
   *  slice, the catch-up and the sweep's metrics. */
  def prune(reproject: Boolean, kind: String, baseline: SweepBaseline, tally: SweepTally): Unit = {
    pruneOrphanCards(reproject, kind, baseline, tally)
    // Drop metadata cached for source rows that no longer exist. Only reachable on a
    // COMPLETE scan — on a truncated one `liveRowKeys` is partial and this would evict
    // live rows' metadata, costing a needless recompute each.
    projection.exclusively(projection.retainRows(kept(tally)))
    // A screenings read that failed prunes none: an unread row is not an orphan.
    baseline.screeningRefs.orElse(if (reproject) reader.findAllScreeningRefsChecked().answered else None).getOrElse {
      logger.warn(s"read-model $kind: the screening ids could not be read — no screening is pruned this tick."); Seq.empty
    }.iterator.filterNot(ref => tally.liveIds(ref.filmId)).foreach { ref => pruneScreening(ref, kind, tally); () }
    pruneUnlistedVenues(kind, baseline, tally)
  }

  /** Prune every card no live row projects to.
   *
   *  The cards as they were BEFORE the scan, when that read was complete: a card written since
   *  (another process, during a rolling deploy) belongs to a row the scan may not have seen, and
   *  diffing a fresh read against `liveIds` pruned it as an orphan. Those cards are the next
   *  sweep's to judge; this one's heals are in `liveIds` either way. A card read that failed judges
   *  none: an unread card is not an orphan. */
  private def pruneOrphanCards(reproject: Boolean, kind: String, baseline: SweepBaseline, tally: SweepTally): Unit = {
    val cardsToJudge = (if (!reproject) baseline.cards else reader.findAllMovieIdsChecked().answered).getOrElse {
      logger.warn(s"read-model $kind: the card ids could not be read — no card is pruned this tick."); Seq.empty }
    OrphanPrune.orphans(cardsToJudge, tally.liveIds).foreach(pruneCard(_, kind, tally))
  }

  /** Delete one orphan card, guarded like every prune write -- unless the stream applied its row since the sweep began. */
  private def pruneCard(id: String, kind: String, tally: SweepTally): Unit =
    tally.pruneFailed |= continuing(s"read-model $kind: pruning card $id failed")(unlessStirred(id.takeWhile(_ != '~'))(deleteFilm(id, tally))).isEmpty

  /** Delete one orphan screenings row, guarded like every prune write -- unless the stream applied its row since the
   *  sweep began. Whether it was deleted. */
  private def pruneScreening(ref: ScreeningRef, kind: String, tally: SweepTally): Boolean =
    continuing(s"read-model $kind: pruning screening ${ref._id} failed") {
      unlessStirred(ref.filmId.takeWhile(_ != '~')) {
        projection.removeScreening(ref)
        tally.prunedScreenings += 1
      }
    }.getOrElse { tally.pruneFailed = true; false }

  /** Prune the venues a live card holds that its row no longer lists at all
   *  (`unlisted`): a removal the stream never applied, which no id check of the CARD can see — the
   *  card stays, its row does too, and only the content check ever rewrote it, up to a day later
   *  (us/chicago served Dracula: A Love Tale at a venue it had left for 22 hours, 2026-09-30).
   *
   *  A stream misses a removal now and then; one sweep finding a great many is far likelier a
   *  comparison gone wrong — the slots-only view disagreeing with the projection about some shape
   *  of row — and pruning on it would blank the served venues of a country. So past the cap the
   *  sweep prunes none of them and says so loudly; the content check still rewrites each row.
   *
   *  Most of what it finds is no miss at all: a removal the stream still holds (the DE/UK/US debounce
   *  keeps a film's re-read up to two minutes) or applies while this sweep runs (then it is left to the stream).
   *  Deleting those is harmless, but only the ones the stream does not then apply are missed removals — the
   *  sweep's verdict ([[SweepVerdict.reportUnlisted]]) tells them apart once the sweep is done. */
  private def pruneUnlistedVenues(kind: String, baseline: SweepBaseline, tally: SweepTally): Unit = {
    val unlisted = tally.unlisted
    val cap      = ReadModelSweeper.unlistedPruneCap(baseline.screeningRefs.fold(0)(_.size))
    if (unlisted.sizeIs > cap) {
      metrics.recordUnlistedVenues(unlisted.size, withheld = true)
      logger.error(s"read-model $kind sweep: ${unlisted.size} venue row(s) whose film no longer lists the venue, over the " +
        s"cap of $cap — pruning NONE; a disagreement between the slots-only view and the projection is likelier than " +
        s"that many missed removals: ${ReadModelSweeper.idsForLog(unlisted.map(_._id))}.")
    } else {
      tally.prunedUnlisted ++= unlisted.filter(pruneScreening(_, kind, tally))
    }
  }

  /** `delete`, holding the projection, unless the stream applied `rowId` since the sweep began: whether it ran. */
  private def unlessStirred(rowId: String)(delete: => Unit): Boolean =
    projection.exclusively(!stirred(rowId) && { delete; true })

  /** The memo's rows a complete sweep keeps: those it saw live, and those the stream applied since it began. */
  private def kept(tally: SweepTally): String => Boolean = row => tally.liveRowKeys(row) || stirred(row)

  // Only the card prune calls this — a film whose source row vanished or was re-keyed
  // (its filmId changed) is dropped wholesale. `recordFilmPruned` is the link-break
  // signal; the document deletes are also counted as reprojection writes.
  private def deleteFilm(filmId: String, tally: SweepTally): Unit = {
    val reason = if (tally.liveRowKeys(filmId.takeWhile(_ != '~'))) PruneReason.VariantGone else PruneReason.RowGone
    projection.removeCard(filmId, audit = "reconcile-prune")
    metrics.recordFilmPruned(reason, 1)
    tally.prunedFilms += 1
  }
}

private[readmodel] object OrphanPrune {
  /** The cards of `cards` no live row projects to. */
  def orphans(cards: Seq[String], liveIds: String => Boolean): Iterator[String] = cards.iterator.filterNot(liveIds)
}
