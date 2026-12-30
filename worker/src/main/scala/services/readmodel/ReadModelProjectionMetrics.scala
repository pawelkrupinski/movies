package services.readmodel

/**
 * Sink for read-model projection churn — how much the worker rewrites the
 * denormalised `web_movies` / `web_screenings` documents, and how often a whole
 * film is removed from the read model.
 *
 * Two signals, both fed from [[ReadModelProjector]]:
 *
 *  - `recordWrite` — one derived document (re)written or removed, by `target`
 *    (movie|screening) and `op` (upsert|delete). `rate()` is the reprojection
 *    volume the worker pushes through the web's two change streams.
 *  - `recordFilmPruned` — a film whose source row vanished or was *re-keyed* (its
 *    `filmId` changed) had all its derived documents dropped in `reconcile`. This
 *    is the event that can briefly 404 a film deep-link while the new key's
 *    documents propagate to the web (the web joins `web_movies`+`web_screenings`
 *    over two independent change streams, so it momentarily drops the film).
 *
 * The worker wires the Prometheus-backed [[services.tasks.WorkerTaskMetrics]];
 * the web and unit tests use [[ReadModelProjectionMetrics.noop]].
 */
trait ReadModelProjectionMetrics {
  def recordWrite(target: String, op: String, count: Int): Unit
  /** A card the PRUNE removed — what the incremental path failed to take back, by
   *  [[ReadModelProjectionMetrics.PruneReason]]. The rule is that this stays at zero:
   *  the change-stream path retires every card it no longer produces, so a pruned card
   *  is a projection defect to chase by its reason, never accepted churn. */
  def recordFilmPruned(reason: String, count: Int): Unit

  /** A card the CHANGE-STREAM path retired because the row no longer produces it —
   *  a variant whose listing vanished, a row deleted or merged away, a row that lost
   *  its readiness — by [[ReadModelProjectionMetrics.RetireReason]]. */
  def recordCardRetired(reason: String): Unit

  /** Documents the rolling CONTENT check rewrote — a stored projection that had drifted
   *  from what its source row projects to — by `cause` ([[ReadModelProjectionMetrics.DriftCause]]):
   *  which part of a card moved, or a venue's screenings row written or removed. Zero is the
   *  healthy reading; the cause says which path is losing writes. */
  def recordDrift(cause: String, documents: Int): Unit

  /** A prune sweep found `rows` venue rows whose film no longer lists the venue -- removals the
   *  change stream did not apply -- and pruned them, or `withheld` them all as over the cap
   *  (`ReadModelSweeper.unlistedPruneCap`). Zero is the healthy reading. */
  def recordUnlistedVenues(rows: Int, fate: ReadModelProjectionMetrics.UnlistedFate): Unit

  /** One `ReadModelProjection.projectAll` ran for a source row. Fed from
   *  [[ReadModelProjector.project]]; `..._calls_total` is how many rows were projected.
   *
   *  Two costs, because they answer different questions and are NOT interchangeable:
   *
   *   - `wallSeconds` — how LONG the projection took. The latency signal: the duration
   *     histogram and its heatmap, where a bright high band means expensive films.
   *   - `cpuSeconds` — how much CPU it BURNED, from [[tools.ThreadCpuClock]]. The
   *     attribution signal: `rate(..._cpu_seconds_total)` in centi-cores is the
   *     projection's true share of worker CPU.
   *
   *  Only `cpuSeconds` may be compared against whole-process CPU. Wall-clock summed
   *  across concurrent projections can exceed the second it is measured in, and on a
   *  throttled box steal inflates it further — it read 45.9 centi-cores against an
   *  18.0 centi-core process total on `kinowo-worker-uk` (2026-07-28), which is what
   *  made it useless for the credit-floor diagnosis it was added for. */
  def recordProject(trigger: ReadModelProjectionMetrics.ProjectTrigger, wallSeconds: Double, cpuSeconds: Double): Unit

  /** The WRITE half of one `project()` call — wall-clock spent in `writer.upsertMovie`/
   *  `writer.upsertScreening(s)`/`writer.deleteScreening(s)` for a single source row, once its
   *  variants are computed. Separate from `recordProject`, which measures only the pure
   *  computation before any write: a row with many cities writes one document per
   *  (card, city, cinema), sequentially, and on 2026-09-08 the UK read model took up to
   *  ~40 minutes to cover all 73 cities of a wide release after its source row became
   *  ready, with no signal distinguishing "still computing" from "still writing" from
   *  "the change-stream event hadn't arrived yet" — this is that signal. A projection
   *  whose write phase runs long while the computation phase (`recordProject`) stays
   *  short points at the write loop itself (city count, Mongo round-trip cost), not at
   *  resolve/synopsisByCity/ratings. `trigger` is what asked for the projection, as in `recordProject`: a
   *  heal or a derivation pass writes a film's venues whole, so only the stream's share says what the
   *  incremental path costs. */
  def recordWriteBurst(trigger: ReadModelProjectionMetrics.ProjectTrigger, seconds: Double): Unit

  /** One projection decided whether to REUSE cached metadata or RECOMPUTE it.
   *  `reused=true` is the optimisation win: the row's metadata inputs were unchanged
   *  (a showtime-only change at an already-present cinema), so `resolve`/`synopsisByCity`/
   *  `ratingsFor` were skipped and only the cheap screenings half re-ran. `reused=false`
   *  is a genuine metadata change (rating / synopsis / new cinema) or a first projection.
   *  The rate of reused vs recomputed is the opt's effectiveness — high reuse under the
   *  showtime-churn the reproject/enrich pipeline generates is the whole point — read it on
   *  `trigger=stream`: the sweeps re-project rows this process has mostly never cached (the
   *  content check reaches each row once a day, the worker restarts on every deploy), so they
   *  recompute by construction. */
  def recordMetadataProjection(trigger: ReadModelProjectionMetrics.ProjectTrigger, outcome: ReadModelProjectionMetrics.MetadataOutcome): Unit

  /** One projection's screenings half: how many venues' rows it REBUILT (the venue's slots
   *  moved since its row was written, or this process never wrote it) and how many it
   *  REUSED unbuilt. A showtime change at one venue of a wide release should read
   *  rebuilt=1 against thousands reused — the building, not the writing, was what made
   *  such a film's re-projection cost seconds on the apply thread. */
  def recordVenueProjection(rebuilt: Int, reused: Int): Unit

  /** One orphan-prune sweep finished. `didWork` is whether it pruned at least one
   *  document — the deletes/re-keys the change stream can't deliver. (Only the prune
   *  is metered now; the full re-projection was retired, and with it its did_work
   *  gate.) `kind` is always `prune`; the label is kept for metric-shape stability. */
  def recordReconcileSweep(kind: String, work: ReadModelProjectionMetrics.SweepWork): Unit

  /** One prune sweep re-projected `rows` source rows written AFTER the `movies` change-stream
   *  cursor's last delivered event — the catch-up for a cursor that is open and silent. Zero
   *  on every sweep is the healthy reading: a live cursor delivers a write within seconds, so
   *  nothing is ever newer than its last delivery. A sustained rate here is the read-model
   *  side of `ChangeStreamMoviesCursorSilent`. Fed from [[ReadModelSweeper.sweep]]. */
  def recordCatchUp(rows: Int): Unit

  /** `rows` ready rows were re-projected because the read model lacked one of their cards or
   *  venues, found by the prune sweep or by the boot check ([[ReadModelProjectionMetrics.HealTrigger]]).
   *  Every such row is one the change-stream path should already have written — a card it
   *  retired and never restored, a slot whose event it missed — so zero is the healthy reading
   *  and any heal is a stream-path defect. On 2026-09-22 a TMDB re-try made rows briefly
   *  unready, the stream retired ~500 cards a day for it, and only the sweep's ~26 heal lines
   *  a day put them back, 30 minutes late each time; that ran for days visible only in logs.
   *  Only rows whose missing card or venue the heal actually WROTE count — a look that found
   *  nothing missing is not a heal, and neither is one that only applied a change the stream
   *  had queued behind the sweep (2026-09-23, US: three such rows paged ReadModelHealsRecurring). */
  def recordHeal(trigger: String, rows: Int): Unit

  /** One card document written, by what moved it: `changed` is the set of card parts
   *  ([[ReadModelProjectionMetrics.CardPart]]) that differ from the card written before,
   *  empty for a card that had none. The single-part share per part says what actually
   *  churns the cards — the `synopsis-by-city` line is the one number behind the proposal
   *  to move that map to its own collection. */
  def recordCardWrite(changed: Set[String]): Unit
}

object ReadModelProjectionMetrics {
  /** Prometheus `target` label values for the writes counter. */
  object Target { val Movie = "movie"; val Screening = "screening" }
  /** Prometheus `op` label values for the writes counter. */
  object Op { val Upsert = "upsert"; val Delete = "delete" }
  /** `kind` label values for the reconcile-sweep counter. Only the prune is metered
   *  now (the full reproject was retired). */
  object ReconcileKind { val Prune = "prune" }
  /** Why the prune still found a card: its row is gone, or the row lives but no longer
   *  projects to that id (a variant whose listing vanished). */
  object PruneReason  { val RowGone = "row-gone"; val VariantGone = "variant-gone" }
  /** Why the change-stream path retired a card on its own. */
  object RetireReason { val VariantGone = "variant-gone"; val RowDeleted = "row-deleted"; val RowUnready = "row-unready" }
  /** Which pass healed a row: the scheduled prune sweep, or the check the projector's boot reads run (`prepare`). */
  object HealTrigger { val Sweep = "sweep"; val Boot = "boot"; val Refile = "refile" }
  /** What asked for one projection — the `trigger` label on `readmodel_project_calls`.
   *  `ReadModelProjectionTriggerUnaccounted` compares only the `stream` share against the three
   *  change-stream cursors' events: every other trigger re-projects rows no event asked for, BY
   *  DESIGN, and each one that was not told apart has fired that rule. The heals did on
   *  2026-09-19; the derivation pass — the whole corpus in eight minutes, once per worker after
   *  a derivation change, which until then meant any snapshot regeneration — did on 2026-09-26
   *  for DE, UK and PL after five such deploys inside an hour. A new way to call `project` has to name itself here, so it cannot hide in the
   *  stream's share. */
  enum ProjectTrigger(val label: String) derives CanEqual {
    /** A change-stream event: `onMovieUpsert`, from any of the three cursors. */
    case Stream      extends ProjectTrigger("stream")
    /** The boot check or the prune sweep, for a row whose card or venue the read model lacks. */
    case Heal        extends ProjectTrigger("heal")
    /** The prune sweep's re-read of rows written after the movies cursor last delivered. */
    case CatchUp     extends ProjectTrigger("catch-up")
    /** The rolling content check's slice, once per prune sweep. */
    case Content     extends ProjectTrigger("content")
    /** The whole-corpus pass a new derivation (`ReadModelDerivation.History`) owes. */
    case Derivation  extends ProjectTrigger("derivation")
    /** A rendered share card landing, re-projected so its card picks it up. */
    case ShareCard   extends ProjectTrigger("share-card")
    /** A first-publish hold ending: expired, or its card can never be made. */
    case HoldRelease extends ProjectTrigger("hold-release")
    /** `reconcile`, the one-shot whole-corpus seed/backfill. */
    case Reproject   extends ProjectTrigger("reproject")
  }
  /** `outcome` label values for the metadata-projection counter. */
  enum MetadataOutcome(val label: String) {
    case Reused     extends MetadataOutcome("reused")
    case Recomputed extends MetadataOutcome("recomputed")
  }
  /** `kind` label values for the unlisted-venue counter: the rows a sweep found, held back as over the cap or pruned. */
  enum UnlistedFate(val label: String) {
    case Withheld extends UnlistedFate("withheld")
    case Pruned   extends UnlistedFate("pruned")
  }
  /** Whether a reconcile sweep changed anything (the counter's `did_work` label). */
  enum SweepWork(val label: String) {
    case DidWork extends SweepWork("true")
    case Idle    extends SweepWork("false")
  }
  object VenueOutcome { val Rebuilt = "rebuilt"; val Reused = "reused" }
  /** The parts of a card a rewrite can move, each a group of fields that change together. */
  object CardPart {
    val Title = "title"; val Poster = "poster"; val Facts = "facts"; val Synopsis = "synopsis"
    val SynopsisByCity = "synopsis-by-city"; val Ratings = "ratings"; val Trailers = "trailers"; val AgeRating = "age-rating"
    val ShareCard = "share-card"
  }
  /** The `cause` of a card write: `new`, the one part that moved, or `multiple`. */
  object CardWriteCause { val New = "new"; val Multiple = "multiple" }
  /** The `cause` of a content-check rewrite: a card's [[CardWriteCause]], or one of these for a
   *  venue's screenings row. */
  object DriftCause { val ScreeningUpsert = "screening-upsert"; val ScreeningDelete = "screening-delete" }

  val Targets: Seq[String]        = Seq(Target.Movie, Target.Screening)
  val Ops:     Seq[String]        = Seq(Op.Upsert, Op.Delete)
  val ReconcileKinds: Seq[String] = Seq(ReconcileKind.Prune)
  val PruneReasons:  Seq[String]  = Seq(PruneReason.RowGone, PruneReason.VariantGone)
  val RetireReasons: Seq[String]  = Seq(RetireReason.VariantGone, RetireReason.RowDeleted, RetireReason.RowUnready)
  val HealTriggers: Seq[String]   = Seq(HealTrigger.Sweep, HealTrigger.Boot, HealTrigger.Refile)
  val MetadataOutcomes: Seq[String] = MetadataOutcome.values.toSeq.map(_.label)
  val VenueOutcomes: Seq[String] = Seq(VenueOutcome.Rebuilt, VenueOutcome.Reused)
  val CardParts: Seq[String] = Seq(CardPart.Title, CardPart.Poster, CardPart.Facts, CardPart.Synopsis,
    CardPart.SynopsisByCity, CardPart.Ratings, CardPart.Trailers, CardPart.AgeRating, CardPart.ShareCard)
  val CardWriteCauses: Seq[String] = Seq(CardWriteCause.New, CardWriteCause.Multiple) ++ CardParts
  val DriftCauses: Seq[String]     = CardWriteCauses ++ Seq(DriftCause.ScreeningUpsert, DriftCause.ScreeningDelete)

  /** The cause label of a write that moved `changed`. */
  def cardWriteCause(changed: Set[String]): String =
    changed.toSeq match {
      case Seq()     => CardWriteCause.New
      case Seq(only) => only
      case _         => CardWriteCause.Multiple
    }

  val noop: ReadModelProjectionMetrics = new ReadModelProjectionMetrics {
    def recordWrite(target: String, op: String, count: Int): Unit = ()
    def recordFilmPruned(reason: String, count: Int): Unit        = ()
    def recordCardRetired(reason: String): Unit                   = ()
    def recordDrift(cause: String, documents: Int): Unit          = ()
    def recordUnlistedVenues(rows: Int, fate: ReadModelProjectionMetrics.UnlistedFate): Unit  = ()
    def recordProject(trigger: ReadModelProjectionMetrics.ProjectTrigger, wallSeconds: Double, cpuSeconds: Double): Unit = ()
    def recordWriteBurst(trigger: ReadModelProjectionMetrics.ProjectTrigger, seconds: Double): Unit = ()
    def recordMetadataProjection(trigger: ReadModelProjectionMetrics.ProjectTrigger, outcome: ReadModelProjectionMetrics.MetadataOutcome): Unit = ()
    def recordVenueProjection(rebuilt: Int, reused: Int): Unit     = ()
    def recordReconcileSweep(kind: String, work: ReadModelProjectionMetrics.SweepWork): Unit = ()
    def recordCatchUp(rows: Int): Unit                              = ()
    def recordHeal(trigger: String, rows: Int): Unit                = ()
    def recordCardWrite(changed: Set[String]): Unit                 = ()
  }
}
