package services.readmodel

import models.{CardId, FilmId, ScreeningId, StoredMovieRecord}
import play.api.Logging
import services.evidence.LatestTitleYear

/** Which whole-corpus pass a sweep makes: the full reconcile, or the cheap prune of what the change stream cannot deliver. */
private[readmodel] enum SweepMode derives CanEqual {
  case Reproject, Prune
}

/**
 * One whole-corpus pass of a [[ReadModelSweeper]] — the FULL reconcile ([[SweepMode.Reproject]]) or the
 * cheap PRUNE sweep: the source scan, the heal of a ready row missing a card or a venue, the prune of
 * what no live row projects to ([[OrphanPrune]]), the rolling content check of one slice
 * ([[SweptProjection.ContentSlices]]), the catch-up of what a silent change stream failed to deliver
 * ([[SweepCatchUp]]), and the sweep's summary line. The sweeper schedules it and judges its heals.
 *
 * @param pruneSeconds the prune's cadence: the content slices are numbered by the clock over it.
 * @param logger the sweeper's: a sweep's lines read as the sweeper's, which they are.
 */
private[readmodel] final class CorpusSweep(
  projection:     SweptProjection,
  derivationPass: Option[ReadModelDerivationPass],
  pruneSeconds:   Long,
  // The destructive half of a complete sweep: the orphans and unlisted venues it deletes.
  orphanPrune:    OrphanPrune,
  // The re-projection of what the `movies` cursor did not deliver, after each prune sweep.
  catchUp:        SweepCatchUp,
  override protected val logger: play.api.Logger
) extends ContinuingSteps with Logging {
  import ReadModelProjectionMetrics.{ProjectTrigger, ReconcileKind}

  // Numbered by the clock, not from zero: a counter each process starts afresh checks
  // slice 0 again after every deploy, and on a day of hourly deploys the rest of the corpus
  // was never reached. Counting on from the clock keeps the next process on the next slice.
  private var sweepCount = projection.clock.instant().getEpochSecond / pruneSeconds

  /** One reconciliation pass over the whole corpus.
   *
   *  [[SweepMode.Reproject]] — the FULL sweep: re-project every ready row (the diff keeps
   *  writes minimal — only genuinely changed documents are written) AND prune. This
   *  is the expensive path (projecting ~1400 rows is a ~1-core burst that, on the old
   *  30-min cadence, filled the 320m heap → GC thrash → CPU-credit starvation). It is
   *  NO LONGER SCHEDULED — the resume-token change stream now catches the upserts it
   *  used to (its only unique job); it runs only via the explicit `reconcile()`
   *  seed/backfill primitive (test/fixture seeding).
   *
   *  [[SweepMode.Prune]] — the CHEAP sweep (`pruneOrphans`): build the live-id set from
   *  `ReadModelProjection.filmIds` (no projection) and prune only. This is the frequent
   *  backstop for DELETES / re-keys the change stream's `onMovieDelete` did not retire
   *  (missed while down, or cards a previous process wrote that `lastCardsByRow` never
   *  saw); the set-difference prune is the correct, cheap way to reconcile them.
   *
   *  Self-healing: the prune diffs the ACTUAL read-model ids
   *  (`reader.findAllMovieIds`/`findAllScreeningRefs`) against the live source, NOT this
   *  process's in-memory `lastMovie` — a film a PRIOR worker process wrote and re-keyed
   *  is invisible to a memory-based prune, which is how a re-key across a restart leaked a
   *  duplicate card permanently. Streaming `foreachRecord` (not a whole-corpus `findAll`)
   *  and id-only read-model reads keep the whole corpus off the heap.
   *
   *  A row that fails to project must not abort the prune (the prune is what removes the
   *  duplicates), so each projection is guarded individually. Returns the rows it healed, whether
   *  it completed (scan, projections and prune), and the unlisted venue rows it pruned.
   *
   *  THE PROJECTION, A ROW AT A TIME. The prune sweep takes the projection ([[SweptProjection.exclusively]]) for each
   *  row's heal, each content-check row and each delete -- never for its reads of the read model or its scan of the
   *  corpus -- so the change stream's applies go on between its rows: holding it for the whole pass stalled the one
   *  apply thread (and the cache listener behind it) for the length of a whole-corpus scan. What the stream applies
   *  meanwhile is what the sweep's verdict hears (`stirred`), and the prune leaves those rows to the stream: it judged
   *  them off a scan the stream has since overtaken. The full reconcile -- a one-shot seed, never scheduled -- still
   *  takes the projection for its whole pass. */
  def sweep(mode: SweepMode)(using LatestTitleYear): (Seq[FilmId], Boolean, Seq[ScreeningRef]) =
    if mode == SweepMode.Reproject then projection.exclusively(pass(mode)) else pass(mode)

  private def pass(mode: SweepMode)(using LatestTitleYear): (Seq[FilmId], Boolean, Seq[ScreeningRef]) = {
    // Log-only label. The reconcile-sweep metric now tracks ONLY the prune (the live,
    // scheduled backstop); the reproject path survives as a test/backfill seed and is
    // no longer metered — the reproject retirement gate it fed has been removed.
    val kind     = if mode == SweepMode.Reproject then "reproject" else ReconcileKind.Prune
    val baseline = readSweepBaseline(mode, kind)
    val tally    = new SweepTally
    // The REPROJECT needs showtimes — it writes them. The PRUNE never looks at one: it
    // computes ids, and `filmIds` derives those from the cinema SLOTS, which the slots-only
    // scan still stitches. So the frequent, scheduled sweep no longer pulls the whole
    // `screenings` collection through WiredTiger twice an hour to throw it away — 177,676
    // rows and 129 MB across the five countries (2026-09-05) against a 1.07 GB cache.
    val scanComplete = projection.scan(showtimesFor(mode))(row => sweepRow(row, mode, kind, baseline, tally)).isComplete
    if !scanComplete then {
      // The source scan failed mid-way (a Mongo batch read threw after its retries —
      // typically a server-selection / socket timeout while the worker is CPU-throttled,
      // the 2026-06-29 01:34–02:19 served-films flap). `liveIds` is therefore a TRUNCATED
      // view, so pruning on it would delete every read-model card whose source row this
      // scan never reached. Keep the (idempotent) projections we did make and SKIP the
      // destructive prune; the next tick reconciles cleanly once reads recover.
      logger.warn(s"read-model $kind: source scan was incomplete (Mongo read failed mid-scan) — " +
        "skipping the prune this tick to avoid deleting live read-model rows; will retry next tick.")
    } else orphanPrune.prune(mode, kind, baseline, tally)
    if mode == SweepMode.Prune && scanComplete then checkContentSlice(kind, tally.liveRowIds)
    sweepCount += 1
    if mode == SweepMode.Prune then catchUp.catchUpUndelivered(kind)
    reportSweep(mode, kind, tally, scanComplete)
    (tally.healed.toSeq, scanComplete && !tally.projectionFailed && !tally.pruneFailed, tally.prunedUnlisted.toSeq)
  }

  /** A reproject writes showtimes, so it reads them; a prune reads the slots alone. */
  private def showtimesFor(mode: SweepMode): models.ShowtimeReading =
    if mode == SweepMode.Reproject then models.ShowtimeReading.Included else models.ShowtimeReading.Skipped

  /** The read model's cards and screenings rows as they are BEFORE a sweep.
   *
   *  A ready row ANY of whose ids has no card is healed in the same pass, before anything is
   *  pruned: on 2026-09-07 the card id scheme changed under a live read model, the prune removed
   *  509 Polish cards as orphans, and the scrapes took an hour to write the new ones — the
   *  ReadModelFilmPruneBurst alert. A prune must never leave a live film without a card, whatever
   *  id its old card carried. "Any", not "none": most of those 509 were VARIANT cards (a "35 lat
   *  po premierze …" banner, a "przedpremiera" listing) whose plain sibling survived, and a heal
   *  that asked only for rows with no card at all left Warszawa 45 films short four hours later.
   *  …and only when that read was COMPLETE: an incomplete keyset scan answers "no cards", and
   *  healing on that answer would re-project every row (the boot burst this design avoids). A
   *  prune that cannot see the cards heals nothing this tick.
   *
   *  The screenings rows are read once for the venue heal and the prune alike. A venue the source
   *  lists (a cinema slot) with no row here is healed like a missing card: a slot written after the
   *  row's last projection stayed invisible while nothing else touched the row. A read that fails —
   *  or stops short, which the keyset scan reports as EMPTY — heals no venue this tick: "no rows" is
   *  not "could not read them". */
  private def readSweepBaseline(mode: SweepMode, kind: String): SweepBaseline = {
    val cards = if mode == SweepMode.Reproject then Some(Seq.empty[CardId]) else projection.reader.findAllMovieIdsChecked().answered
    if mode == SweepMode.Prune && cards.isEmpty then logger.warn(s"read-model $kind: the card ids could not be read — no row is healed this tick.")
    SweepBaseline(cards, if mode == SweepMode.Reproject then None else projection.reader.findAllScreeningRefsChecked().answered)
  }

  /** One row of a sweep's scan: note its live ids and the venues it no longer lists, then, holding the projection,
   *  re-project it (a reproject sweep) or heal what it is missing (a prune sweep). */
  private def sweepRow(row: StoredMovieRecord, mode: SweepMode, kind: String, baseline: SweepBaseline, tally: SweepTally)(using LatestTitleYear): Unit =
    if row.readyToProject then {
      // Card ids, venue ids and the projection all come off ONE partition of the row.
      val partition = projection.partition(row)
      val ids = partition.filmIds
      tally.liveIds ++= ids
      tally.liveRowKeys += row.id
      tally.liveRowIds  += row.id
      // The slots-only view lists every venue the row has a slot at, spent or not, so a venue
      // outside it is one the row has left — never a phantom.
      baseline.screeningsByCard.foreach { byCard =>
        lazy val listed = partition.screeningIds.toSet
        ids.foreach(card => byCard.getOrElse(card, Nil).foreach(ref => if !listed(ref._id) then tally.unlisted += ref))
      }
      projection.exclusively {
        projection.noteRowCards(row.id, ids.toSet)
        if mode == SweepMode.Reproject then
          continuing(s"read-model $kind: a row failed to project")(tally.reprojected += projection.project(partition, ProjectTrigger.Reproject))
            .getOrElse { tally.projectionFailed = true }
        else if baseline.cardsRead then healIfMissing(row, partition, ids, kind, baseline, tally)
      }
    }

  /** On the projection's writer. Heal a row one of whose cards or venues the baseline lacks. */
  private def healIfMissing(row: StoredMovieRecord, partition: ReadModelProjection.Partition, ids: Seq[CardId], kind: String,
                            baseline: SweepBaseline, tally: SweepTally)(using LatestTitleYear): Unit = {
    val metadataHash = ReadModelProjection.metadataHash(row)
    val absentCards  = ids.filterNot(baseline.cardIds)
    val absentVenues =
      baseline.screeningIds.fold(Seq.empty[ScreeningId])(has => partition.screeningIds.filterNot(has))
        .filterNot(projection.phantomsOf(row.id, metadataHash))   // looked already; nothing to write
    if absentCards.nonEmpty || absentVenues.nonEmpty then
      continuing(s"read-model $kind: a row missing a projection failed to project") {
        if projection.heal(row.id, metadataHash, absentCards, absentVenues) == HealOutcome.Repaired then tally.healed += row.id
      }: Unit // `continuing` logged a failed heal
  }

  /** THE ROLLING CONTENT CHECK: one slice of the corpus per sweep, read whole
   *  and re-projected, so a row whose stored projection has drifted is corrected within a day even
   *  though nothing about it changes again. Deterministic by row id, so the slices partition the
   *  corpus rather than sampling it, and every row is reached. */
  private def checkContentSlice(kind: String, liveRowIds: collection.Seq[FilmId])(using LatestTitleYear): Unit = {
    val slice = math.floorMod(sweepCount, SweptProjection.ContentSlices.toLong).toInt
    val _ = reprojectSlice(liveRowIds, slice, s"$kind sweep", projection.read(_, models.ShowtimeReading.Included), projection.projectRow(_, ProjectTrigger.Content))
    derivationPass.foreach(_.armIfUnchecked(sliceWalk(liveRowIds.toVector)))
  }

  /** A sweep's metric and summary line. A `prune` sweep with didWork=true is the deletes/re-keys
   *  the change stream can't deliver, surfaced as kinowo_worker_readmodel_reconcile_sweeps. */
  private def reportSweep(mode: SweepMode, kind: String, tally: SweepTally, scanComplete: Boolean): Unit = {
    val didWork = tally.reprojected > 0 || tally.prunedFilms > 0 || tally.prunedScreenings > 0
    if mode == SweepMode.Prune then projection.metrics.recordReconcileSweep(ReconcileKind.Prune, if didWork then ReadModelProjectionMetrics.SweepWork.DidWork else ReadModelProjectionMetrics.SweepWork.Idle)
    logger.info(s"read-model $kind sweep: reprojected ${tally.reprojected} doc(s), pruned ${tally.prunedFilms} film(s) + " +
      s"${tally.prunedScreenings} orphan screening(s)${if scanComplete then "" else " [scan INCOMPLETE — prune skipped]"}.")
  }

  /** Re-project every row of `rowIds` in content slice `slice`, each `read` by id and handed to `project` while it
   *  holds the projection (one row at a time): the documents written, and whether every row was read and
   *  projected (a row gone since `rowIds` was taken counts as done — its cards are the prune's). */
  private def reprojectSlice(rowIds: Iterable[FilmId], slice: Int, what: String,
                             read: FilmId => tools.ReadOutcome[StoredMovieRecord],
                             project: StoredMovieRecord => Int): (Int, Boolean) = {
    var written  = 0
    var complete = true
    rowIds.iterator.filter(SweptProjection.contentSliceOf(_) == slice).foreach { id =>
      val projected = continuing(s"read-model $what: a row in content slice $slice failed to project") {
        projection.exclusively {
          read(id) match {
            case tools.ReadOutcome.Answered(row)      => written += project(row)
            case _: tools.ReadOutcome.Absent     => ()
            case _: tools.ReadOutcome.Failed     => complete = false
          }
        }
      }
      if projected.isEmpty then complete = false
    }
    (written, complete)
  }

  /** The walk a derivation pass makes over `rowIds`, a slice at a time: each row read whole and re-projected, or, for a
   *  cards-only derivation, read slots-only — no `screenings` read — and its cards alone re-projected (`projectCards`). */
  private def sliceWalk(rowIds: Vector[FilmId]): ReadModelDerivationPass.SliceWalk = new ReadModelDerivationPass.SliceWalk {
    def rows: Int = rowIds.size
    def reproject(slice: Int, scope: DerivationScope): (Int, Boolean) =
      val latestYear = LatestTitleYear.of(projection.clock) // the slice's one read (CLAUDE.md, "Read once")
      given LatestTitleYear = latestYear
      if scope == DerivationScope.Cards then
        reprojectSlice(rowIds, slice, "derivation pass (cards)",
                       projection.read(_, models.ShowtimeReading.Skipped), row => projection.projectCards(projection.partition(row)))
      else
        reprojectSlice(rowIds, slice, "derivation pass", projection.read(_, models.ShowtimeReading.Included), projection.projectRow(_, ProjectTrigger.Derivation))
  }
}

private[readmodel] object CorpusSweep {
  /** A pass over `projection` with its orphan prune and catch-up, every part logging under the sweeper's `logger`;
   *  `stirred`, asked holding the projection, says whether the stream applied a row since the running sweep began. */
  def apply(projection: SweptProjection, derivationPass: Option[ReadModelDerivationPass], pruneSeconds: Long,
            stirred: FilmId => Boolean, logger: play.api.Logger): CorpusSweep =
    new CorpusSweep(projection, derivationPass, pruneSeconds, new OrphanPrune(projection, stirred, logger),
      new SweepCatchUp(projection, logger), logger)
}
