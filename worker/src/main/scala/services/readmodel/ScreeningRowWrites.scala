package services.readmodel

import models.{CardId, CityScreening, ScreeningId}

/**
 * The screenings half of the [[ReadModelProjector]]'s writes: which of a card's venue rows to build — only those whose
 * inputs moved since their row was written — and the diff of the rows built against what [[ScreeningMemo]] remembers
 * writing, so only the rows that changed are upserted and only the rows gone are deleted. Its caller runs on the memo's
 * writer.
 */
private[readmodel] final class ScreeningRowWrites(writer: ReadModelWriter, metrics: ReadModelProjectionMetrics, lastScreenings: ScreeningMemo) {
  import ReadModelProjectionMetrics.{Op, Target}

  /** Build the screenings rows of one card — but only for the venues
   *  whose inputs moved since their row was written. A venue whose [[WrittenScreening]]
   *  carries the same input hash already has exactly the row it would build, so it is
   *  carried as `None`: still a live id (not deleted), not rebuilt, not rewritten. This is
   *  what turns a showtime change at one venue of a wide release from thousands of rows
   *  built into one. A memo that cannot vouch — seeded from the read model at boot, or
   *  dropped by a heal — has no input hash, so every such venue is rebuilt. */
  def plan(filmId: CardId, venues: Seq[ReadModelProjection.VenueScreening]): Seq[PlannedScreening] = {
    val planned  = venues.map { venue =>
      val input = venue.inputHash
      val built = if lastScreenings.get(filmId, venue._id).exists(_.input.contains(input)) then None else Some(venue.screening)
      PlannedScreening(venue._id, input, built)
    }
    val rebuilt = planned.count(_.built.isDefined)
    metrics.recordVenueProjection(rebuilt = rebuilt, reused = planned.size - rebuilt)
    planned
  }

  /** Write the planned rows of one card where they changed, and delete the rows it no longer has: the diff written
   *  (its caller audits the rows deleted). */
  def diff(filmId: CardId, next: Seq[PlannedScreening]): ScreeningDiff = {
    val changes = ScreeningRowWrites.changesOf(lastScreenings.of(filmId), next)
    writer.upsertScreenings(changes.upserts)
    changes.deletes.foreach(writer.deleteScreening)
    if changes.upserts.nonEmpty then metrics.recordWrite(Target.Screening, Op.Upsert, changes.upserts.size)
    if changes.deletes.nonEmpty then metrics.recordWrite(Target.Screening, Op.Delete, changes.deletes.size)
    lastScreenings.update(filmId, changes.memory)
    ScreeningDiff(changes.upserts.map(_._id), changes.deletes)
  }

  /** Rebuild only the changed venues' rows of `card`: every other row of the
   *  card is carried as written — the whole-film projection would plan it unbuilt from the same
   *  inputs (and a row whose stored content drifted is the content check's, as it is under any
   *  venue apply). Every venue of `changed` has a row already (the venue plan declines one appearing). */
  def applyVenues(card: CardId, changed: Seq[ReadModelProjection.VenueScreening]): Unit = {
    val applied = ScreeningRowWrites.venuesApplied(venue => lastScreenings.get(card, venue._id), changed)
    applied.upserts.foreach(writer.upsertScreening)
    if applied.upserts.nonEmpty then metrics.recordWrite(Target.Screening, Op.Upsert, applied.upserts.size)
    metrics.recordVenueProjection(rebuilt = changed.size, reused = lastScreenings.size(card) - changed.size)
    lastScreenings.updateRows(card, applied.updated)
  }
}

private[readmodel] object ScreeningRowWrites {
  /** What a card's diff writes: the rows to upsert, the venues whose rows to delete, and what the projector
   *  remembers of the card afterwards. */
  final case class Changes(upserts: Seq[CityScreening], deletes: Seq[ScreeningId], memory: Map[ScreeningId, WrittenScreening])

  /** What a venue-only apply writes: the memo rows it leaves, and the screenings whose document moved. */
  final case class VenuesApplied(updated: Seq[(ScreeningId, WrittenScreening)], upserts: Seq[CityScreening])

  /** A venue whose input hash is the one remembered is kept as it stands; any other is rebuilt, and written only when
   *  its output differs from the remembered one. `prior` is the memo's row for a venue; one it does not
   *  hold is written. */
  def venuesApplied(prior: ReadModelProjection.VenueScreening => Option[WrittenScreening],
                    changed: Seq[ReadModelProjection.VenueScreening]): VenuesApplied = {
    val upserts = Seq.newBuilder[CityScreening]
    val updated = changed.map { venue =>
      val input = venue.inputHash
      val known = prior(venue)
      venue._id -> known.filter(_.input.contains(input)).getOrElse {
        val screening = venue.screening
        val output    = screening.##
        if !known.exists(_.output == output) then upserts += screening
        WrittenScreening(output, Some(input))
      }
    }
    VenuesApplied(updated, upserts.result())
  }

  /** The writes taking a card from what was `previous`ly written to `next`: a rebuilt row is written only when its
   *  hash moved; a row not rebuilt keeps its remembered output (`plan` only skips a venue whose entry vouches for
   *  its row); a venue no longer planned is deleted. */
  def changesOf(previous: Map[ScreeningId, WrittenScreening], next: Seq[PlannedScreening]): Changes = {
    val upserts = Seq.newBuilder[CityScreening]
    val memory = next.map { planned =>
      val output = planned.built match {
        case Some(screening) =>
          val hash = screening.##
          if !previous.get(planned._id).exists(_.output == hash) then upserts += screening
          hash
        case None => previous(planned._id).output
      }
      planned._id -> WrittenScreening(output, Some(planned.input))
    }.toMap
    Changes(upserts.result(), previous.keysIterator.filterNot(memory.contains).toSeq, memory)
  }
}
