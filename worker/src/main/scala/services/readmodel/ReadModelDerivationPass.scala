package services.readmodel

import play.api.Logging
import tools.TickRun

/** THE DERIVATION PASS: one content slice of the whole-corpus re-projection a derivation change
 *  owes, per tick.
 *
 *  A deploy that changes what the projection DERIVES from an unchanged row moves no row, so the
 *  change stream re-projects nothing and each stored card keeps the old derivation until the
 *  rolling content check reaches its slice — up to a day. On 2026-09-24 the poster selection
 *  changed that way and `ReadModelContentMismatch` held ~2.5 h, until a human forced a
 *  whole-corpus content check by hand. So the first complete prune sweep ([[ReadModelSweeper]])
 *  hands this pass a walk over the rows it saw ([[armIfUnchecked]]); the pass compares this code's
 *  derivation ([[ReadModelDerivation.current]]) with the one the store recorded and, when they
 *  differ, walks the same 48 content slices over every one of them — one slice per tick ([[advance]]), each
 *  on the writer a row at a time, so the change stream keeps flowing and Mongo takes a
 *  slice's reads at a time: the whole corpus in 8 minutes, inside the content audit's
 *  15-minute re-check. Diff-based like every projection, so only cards that moved are written.
 *  When only card fields moved it reads each row slots-only and re-projects its cards alone.
 *  Each complete slice records the pass's progress, so a restart resumes rather than repeats.
 *  Only a pass that read and projected every row records the new version; one that did not
 *  leaves the old one, and the next sweep starts it again from the first slice that missed a
 *  row. Nothing happens when the store's version is this process's.
 *
 *  Built by the composition root (`ReadModelWiring`); the sweeper that arms it walks the rows, over its
 *  projector's `projection`, and schedules its slices.
 */
class ReadModelDerivationPass(
  // Which derivation the stored read model was last re-projected whole under — see
  // [[ReadModelDerivationMarker]]. `none` owes no pass.
  derivationMarker:  ReadModelDerivationMarker = ReadModelDerivationMarker.none,
  // Every derivation this code knows, the last its own: what a store behind it is owed (see
  // [[ReadModelDerivation.owedSince]]). A parameter so a spec can stage a history.
  derivationHistory: Seq[Derivation] = ReadModelDerivation.History
) extends ContinuingSteps with Logging {
  import ReadModelDerivationPass.{Armed, Pass, Slice, SliceWalk, TickSeconds}
  import SweptProjection.ContentSlices

  // The version this code derives under: the history's last.
  private val currentVersion = ReadModelDerivation.latestOf(derivationHistory)

  // Where the whole-corpus re-projection a derivation change owes stands.
  // Advanced and armed on the sweeper's one scheduler thread; an atomic reference for a spec driving it from its own.
  private val state = new java.util.concurrent.atomic.AtomicReference[Pass](Pass.Unchecked)

  /** On the sweeper's thread. Unless the store's derivation has been read already (and found current, or
   *  a pass started), read it and arm the pass it owes over `walk` — the rows a complete sweep saw. */
  private[readmodel] def armIfUnchecked(walk: => SliceWalk): Unit =
    if state.get() == Pass.Unchecked then arm(walk)

  /** On the sweeper's thread. Read which derivation the stored read model was last re-projected whole
   *  under and, when this code derives another, start the pass it owes over `walk` — the cards
   *  alone when every derivation since moved only cards ([[ReadModelDerivation.owedSince]]), and
   *  from the slice a previous process's pass towards the same version had reached. A read that
   *  fails decides nothing: the next sweep reads again. */
  private def arm(walk: SliceWalk): Unit =
    (for recorded <- derivationMarker.recorded(); progress <- derivationMarker.progress() yield (recorded, progress)) match {
      case scala.util.Failure(exception) =>
        logger.warn(s"read-model derivation pass: the recorded derivation could not be read (${exception.getMessage}) — " +
          "asking again next sweep.")
      case scala.util.Success((recorded, progress)) =>
        ReadModelDerivationPass.armed(walk, recorded, progress, derivationHistory) match {
          case Armed.Current(stale) =>
            state.set(Pass.Current)
            stale.foreach(resetStaleProgress)
          case Armed.Owed(running, from) =>
            state.set(running)
            announce(running, recorded, from)
        }
    }

  /** Progress towards some other version is void once this store is current under this code: a pass
   *  for version B stopped at slice k, then a rollback to A (current), and A's change-stream
   *  projections rewrite cards in slices before k under A. Resumed at k on the roll forward, B's pass
   *  would never reach them — so the progress starts over. */
  private def resetStaleProgress(reset: DerivationProgress): Unit =
    val _ = continuing("read-model derivation pass: resetting a stale pass's progress failed; a later pass may resume past rows it owes") { // a failure is logged by continuing
      derivationMarker.recordProgress(reset)
    }

  private def announce(running: Pass.Running, recorded: Option[DerivationVersion], from: Int): Unit =
    logger.warn(s"read-model derivation pass: the stored read model was derived under " +
      s"${recorded.fold("no recorded version")(_.toString)}, this worker derives ${currentVersion} — re-projecting " +
      s"${if running.scope == DerivationScope.Cards then "the cards of" else "all"} ${running.walk.rows} row(s), one content slice of " +
      s"$ContentSlices every ${TickSeconds}s" +
      (if from > 0 then s", resuming at slice $from where an earlier pass stopped." else "."))

  /** One slice of the pass, when one is running.
   *
   *  As a tick's run: [[TickRun.Incomplete]] when the slice missed a row, or its progress or the
   *  pass's derivation could not be recorded (each logged) — a pass owed and failing every slice
   *  must go stale. Nothing owed is a completed run. The slice's rows hold the projection one at a time (the walk's),
   *  never the slice as a whole: the change stream applies between them. */
  def advance(): TickRun = {
    state.get() match {
      case running: Pass.Running =>
        val (written, complete) = running.walk.reproject(running.nextSlice, running.scope)
        val progressRecorded = ReadModelDerivationPass.afterSlice(running, written, complete, currentVersion) match {
          case Slice.Continue(next, progress) =>
            state.set(next)
            progress.forall(recorded =>
              continuing("read-model derivation pass: recording its progress failed; a restart repeats this slice") {
                derivationMarker.recordProgress(recorded)
              }.isDefined)
          case Slice.Finished(done) =>
            state.set(finish(done))
            true
        }
        TickRun.completedWhen(complete && progressRecorded && state.get() != Pass.Unchecked)
      case _ => TickRun.Completed
    }
  }

  /** A pass past its last slice: recorded when it read and projected every
   *  row, otherwise left unrecorded for the next sweep to run again. */
  private def finish(done: Pass.Running): Pass =
    if !done.complete then {
      logger.warn(s"read-model derivation pass: re-projected ${done.walk.rows} row(s), rewrote ${done.written} " +
        "document(s), but some rows could not be read or projected — the derivation stays unrecorded and the " +
        "next sweep runs the pass again.")
      Pass.Unchecked
    } else
      continuing("read-model derivation pass: recording the derivation failed; the next sweep runs the pass again") {
        derivationMarker.record(currentVersion)
        logger.info(s"read-model derivation pass: re-projected ${done.scope.reprojected}" +
          s"all ${done.walk.rows} row(s) under ${currentVersion}, rewriting ${done.written} document(s); recorded.")
        Pass.Current
      }.getOrElse(Pass.Unchecked)
}

object ReadModelDerivationPass {
  /** Seconds between two slices of a derivation pass: 48 slices, the whole corpus in 8 minutes. */
  private[readmodel] val TickSeconds = 10L

  /** The rows a complete prune sweep saw, walked one content slice at a time: what a derivation pass re-projects,
   *  without knowing the rows or how they are read ([[CorpusSweep]] walks them). */
  private[readmodel] trait SliceWalk {
    /** How many rows the walk covers. */
    def rows: Int
    /** Re-project the rows in content slice `slice`, holding the projection a row at a time — their cards alone for a
     *  `Cards` scope: the documents written, and whether every row was read and projected. */
    def reproject(slice: Int, scope: DerivationScope): (Int, Boolean)
  }

  /** What a booted worker owes of the derivation: nothing (a stale pass's progress to reset, when one is recorded) or a
   *  pass, to start at slice `from`. */
  private[readmodel] enum Armed {
    case Current(staleProgress: Option[DerivationProgress])
    case Owed(running: Pass.Running, from: Int)
  }

  /** What the pass does after a slice: run on (recording `progress` while every slice so far was complete, so a restart
   *  resumes after it and a pass that missed a row starts over from the first slice it missed one in), or finish. */
  private[readmodel] enum Slice {
    case Continue(next: Pass.Running, progress: Option[DerivationProgress])
    case Finished(done: Pass.Running)
  }

  /** The pass the recorded derivation and progress owe over `walk`: progress towards some other version is void once
   *  the store is current under this code, and a pass resumes only from progress towards this version. */
  private[readmodel] def armed(walk: SliceWalk, recorded: Option[DerivationVersion], progress: Option[DerivationProgress],
                               history: Seq[Derivation]): Armed = {
    val current = ReadModelDerivation.latestOf(history)
    ReadModelDerivation.owedSince(recorded, history) match {
      case None        => Armed.Current(progress.filter(_ != DerivationProgress(current, 0)).map(_ => DerivationProgress(current, 0)))
      case Some(scope) =>
        val from = progress.collect { case DerivationProgress(`current`, next) => next }.getOrElse(0)
        Armed.Owed(Pass.Running(walk, scope, nextSlice = from, written = 0, complete = true), from)
    }
  }

  /** `running` after a slice that wrote `written` documents and was `complete` or not. */
  private[readmodel] def afterSlice(running: Pass.Running, written: Int, complete: Boolean, version: DerivationVersion): Slice = {
    val next = running.copy(nextSlice = running.nextSlice + 1, written = running.written + written, complete = running.complete && complete)
    if next.nextSlice < SweptProjection.ContentSlices then Slice.Continue(next, Option.when(next.complete)(DerivationProgress(version, next.nextSlice)))
    else Slice.Finished(next)
  }

  /** Where the whole-corpus re-projection a derivation change owes stands. */
  private[readmodel] sealed trait Pass derives CanEqual
  private[readmodel] object Pass {
    /** The store's recorded derivation has not been read (yet, or again after a failed pass). */
    case object Unchecked extends Pass
    /** The store was derived under this process's version: nothing owed. */
    case object Current extends Pass
    /** Re-projecting `walk`'s rows (their cards alone, for a `Cards` scope), slice `nextSlice` next;
     *  `complete` while every row so far was read and projected. */
    final case class Running(walk: SliceWalk, scope: DerivationScope, nextSlice: Int, written: Int,
                             complete: Boolean) extends Pass
  }
}
