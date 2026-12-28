package modules.wiring

import services.identity.{EvidenceRatingGate, IdentityCalibration}
import models.RatingGate
import services.readmodel.{BootCorpusStudy, MongoReadModelDerivationMarker, MongoReadModelRepository, ReadModelBoot, ReadModelDerivationPass, ReadModelProjector, ReadModelReader, ReadModelSweeper, ReadModelWriter, ShareCardGate, StreamApplyWait}
import settings.ShareCardFirstHold

/** ── Denormalised read model (web_movies + web_screenings) ───────────────────
 *  The worker projects every `movies` write into the two read-model collections
 *  the serving app consumes. One impl is both reader (boot-seed the diff state)
 *  and writer (upsert/delete the derived documents). */
trait ReadModelWiring { self: WorkerWiring =>

  // Typed as the read+write intersection so test wirings can swap in
  // `InMemoryReadModelRepository` (Mongo-free fixture replay).
  lazy val readModelRepository: ReadModelReader & ReadModelWriter = new MongoReadModelRepository(mongoConnection.database, decodeFailures = corpusMetrics, stopwatch = stopwatch)
  // The projector's thread — its learning off the boot thread — and the sweeper's paced passes; the wiring's
  // stop() shuts it down, as does the projector's boot's.
  lazy val readModelScheduler: java.util.concurrent.ScheduledExecutorService =
    threadPools.scheduler("read-model-projector")
  lazy val readModelProjector = ReadModelProjector(movieRepository, readModelRepository, readModelRepository, readModelMetrics,
    shareCardGate = readModelShareCardGate, clock = clock,
    ratingGate = ratingGate, stopwatch = stopwatch, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
  // The projector's boot reads and its change-stream subscription, on the projector's thread; stopped with the wiring.
  lazy val readModelBoot = managedResources.stopping(new ReadModelBoot(readModelProjector, readModelScheduler,
    bootStudy = Some(readModelBootStudy)))
  // The first-publish gate: a brand-new card is held back waiting for its share card, at most this long,
  // then published anyway with the fallback image and `shareCardPending` set.
  lazy val readModelShareCardGate: ShareCardGate = new ShareCardGate(shareCardLedger,
    configuration.shareCardFirstHold(ShareCardFirstHold(ShareCardGate.DefaultFirstCardHold)))
  // The whole-corpus passes over the projector's read model — its boot heal, the prune sweep and the
  // derivation pass — under its lock. The worker's boot schedules them once the projector watches.
  lazy val readModelSweeper: ReadModelSweeper = ReadModelSweeper(readModelProjector.projection,
    pruneInterval  = configuration.readModelPruneInterval(ReadModelSweeper.DefaultPruneInterval),
    pruneBootDelay = configuration.readModelPruneBootDelay(ReadModelSweeper.DefaultPruneBootDelay),
    awaitStreamApplied = StreamApplyWait.sleeping(sleep),
    derivationPass = Some(readModelDerivationPass))
  // The whole-corpus re-projection a derivation change owes, armed by the sweeper's first complete sweep.
  lazy val readModelDerivationPass: ReadModelDerivationPass = new ReadModelDerivationPass(
    derivationMarker = new MongoReadModelDerivationMarker(mongoConnection.database, clock))
  // What the projector's boot reads take from the cache's boot hydrate (see BootCorpusStudy).
  lazy val readModelBootStudy: BootCorpusStudy = new BootCorpusStudy(titleNormalizer, clock)

  // ── Identity phase 3: confidence-gated ratings (docs/design/identity-resolver.md §15) ──────
  // A staged migration, country by country ([[ReadModelWiring.RatingGateCountries]]): on, a card whose
  // stored evidence the calibration artefact scores below its display threshold is served without ratings.
  lazy val ratingGate: RatingGate =
    if ReadModelWiring.ratingGateOn(country, configuration.identityRatingGate) then EvidenceRatingGate(IdentityCalibration.ratingGate)
    else RatingGate.off
}

object ReadModelWiring {

  /** The countries whose cards are served through the rating gate: the two the deploy overlays switched on with
   *  `KINOWO_IDENTITY_RATING_GATE=true` before the choice moved here. */
  val RatingGateCountries: Set[models.Country] = Set(models.Country.Germany, models.Country.Spain)

  /** Whether `country`'s cards go through the rating gate: its own choice, or `KINOWO_IDENTITY_RATING_GATE`
   *  set — still read, so an overlay that sets it keeps the gate on wherever it does. */
  def ratingGateOn(country: models.Country, switched: settings.IdentityRatingGateEnabled): Boolean =
    RatingGateCountries(country) || switched.value
}
