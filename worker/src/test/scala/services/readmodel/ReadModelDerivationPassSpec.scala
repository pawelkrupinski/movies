package services.readmodel

import java.util.concurrent.atomic.AtomicInteger
import tools.SpecClock.given

import models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemoryMovieRepository, UnreadableByIdMovieRepository}
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.SpecCleanup.afterwards
import tools.ThePoint.thePoint


/**
 * THE DERIVATION PASS. On 2026-09-24 a deploy changed which poster the projection picks for an
 * unchanged row. No row moved, so no card was re-projected except those the rolling content check
 * reached — one slice of 48 per 30-minute sweep — and `ReadModelContentMismatch` held for ~2.5 h
 * until a human set `KINOWO_READMODEL_CONTENT_SLICES=1`. The projector now keeps the version its
 * cards were derived under beside the read model and, when a boot finds another one there,
 * re-projects every row once, a slice per tick, and then records its own.
 *
 * The derivation change is staged as it looks from the store: every source row unchanged, every
 * stored card carrying what the OLD code derived (a poster the new code no longer picks).
 */
class ReadModelDerivationPassSpec extends AnyFlatSpec with Matchers {

  private val OldPoster = "https://old-derivation.example/poster.jpg"
  private val Films     = (1 to 12).map(n => s"Film $n")

  private def record(title: String, tmdbId: Int): MovieRecord =
    tools.MultikinoFilm.record(title, tmdbId, poster = s"https://mk/poster-$tmdbId.jpg")

  /** A corpus projected by the old code: the rows as they are, the cards with the old poster. */
  private def derivedByOldCode(repository: InMemoryMovieRepository): InMemoryReadModelRepository = {
    Films.zipWithIndex.foreach { case (title, i) => repository.upsert(title, Some(2024), record(title, i + 1)) }
    val rm = new InMemoryReadModelRepository()
    repository.findAll().foreach { row =>
      val (card, screenings) = ReadModelProjection.project(row, titleNormalizer)
      rm.upsertMovie(card.copy(posterUrl = Some(OldPoster)))
      screenings.foreach(rm.upsertScreening)
    }
    rm
  }

  private def staleCards(rm: InMemoryReadModelRepository): Int = rm.findAllMovies().count(_.posterUrl.contains(OldPoster))

  private def booted(repository: InMemoryMovieRepository, rm: InMemoryReadModelRepository,
                     marker: ReadModelDerivationMarker,
                     metrics: ReadModelProjectionMetrics = ReadModelProjectionMetrics.noop,
                     history: Seq[Derivation] = ReadModelDerivation.History): (ReadModelBoot, ReadModelSweeper, ReadModelDerivationPass) = {
    val projector = ReadModelProjector(repository, rm, rm, metrics, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned)
    val projectorBoot = new ReadModelBoot(projector, ReadModelProjectorFixtures.scheduler())
    val pass      = new ReadModelDerivationPass(derivationMarker = marker, derivationHistory = history)
    val sweeper   = ReadModelSweeper(projector.projection, derivationPass = Some(pass))
    projectorBoot.start(sweeper)   // seeds its memo from the store, as a restart does
    (projectorBoot, sweeper, pass)
  }

  "a boot that finds another derivation recorded" should
    "re-project every row once, one content slice per tick, and then record its own" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"))
    val (boot, sweeper, pass) = booted(repository, rm, marker)

    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()   // the first sweep reads the marker and arms the pass
        (1 to 47).foreach(_ => pass.advance())
        withClue("the pass is paced — a slice per tick — so it is not done before the last slice: ") {
          marker.current shouldBe Some("an-older-derivation")
        }
        pass.advance()

        staleCards(rm) shouldBe 0
        marker.current shouldBe Some(ReadModelDerivation.current.value)
      }
    }
  }

  // The pass re-projects the whole corpus with no change-stream event behind any of it, so it must
  // not land in the stream's share of readmodel_project_calls: on 2026-09-26 five deploys inside an hour, each
  // carrying a new derivation version, ran it on every worker, and ReadModelProjectionTriggerUnaccounted
  // fired for DE, UK and PL at 1-2 projections/s over their events.
  "the derivation pass" should "meter its projections as its own trigger, never as the change stream's" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = derivedByOldCode(repository)
    val metrics    = new RecordingReadModelProjectionMetrics()
    val (boot, sweeper, pass) = booted(repository, rm, new InMemoryReadModelDerivationMarker(Some("an-older-derivation")), metrics)

    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()
        (1 to 48).foreach(_ => pass.advance())

        metrics.projectCalls(ReadModelProjectionMetrics.ProjectTrigger.Derivation) shouldBe Films.size
        metrics.projectCalls(ReadModelProjectionMetrics.ProjectTrigger.Stream) shouldBe 0
      }
    }
  }

  "a store with no derivation recorded" should "be re-projected whole — the first boot after the marker existed" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(None)
    val (boot, sweeper, pass) = booted(repository, rm, marker)

    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()
        (1 to 48).foreach(_ => pass.advance())

        staleCards(rm) shouldBe 0
        marker.current shouldBe Some(ReadModelDerivation.current.value)
      }
    }
  }

  "a boot that finds its own derivation recorded" should "leave the corpus to the rolling content check" in {
    val clock      = new tools.MutableClock(java.time.Instant.parse("2026-09-07T10:00:00Z"))
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer, clock = clock)
    val rm         = derivedByOldCode(repository)
    // Written long before this boot, as a corpus derived by an older release is, and delivered
    // since — so the silent-cursor catch-up, overlap and all, has no reason to read it again.
    clock.advance(services.movies.MovieRepository.CatchUpOverlap.multipliedBy(3))
    val _ = repository.changeStreamLiveness.delivered(tools.ChangeStreamLiveness.Movies)
    val (boot, sweeper, pass) = booted(repository, rm, new InMemoryReadModelDerivationMarker(Some(ReadModelDerivation.current.value)))

    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()   // repairs one slice at most
        val writesAfterSweep = rm.movieUpserts.size
        (1 to 48).foreach(_ => pass.advance())

        rm.movieUpserts.size shouldBe writesAfterSweep
        staleCards(rm) should be > 0
      }
    }
  }

  /** A corpus the old code projected and marked, its rows readable until a test says otherwise. */
  private def readableOldCorpus(): (UnreadableByIdMovieRepository, InMemoryReadModelRepository, InMemoryReadModelDerivationMarker) = {
    val repository = new UnreadableByIdMovieRepository(titleNormalizer = titleNormalizer)
    repository.failing.set(false)
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"))
    (repository, rm, marker)
  }

  "a row that cannot be read during the pass" should "keep the old marker, so the next sweep runs the pass again" in {
    val (repository, rm, marker) = readableOldCorpus()
    val (boot, sweeper, pass) = booted(repository, rm, marker)

    thePoint {
      afterwards(boot.stop()) {
        // Each slice as its tick runs it: a slice that missed a row is not a completed run, so a pass failing every slice
        // goes stale (it completed every one, and read-model-derivation-pass could never fire).
        val ticks = new tools.RecordingTickRecorder
        def slice(): Unit = tools.ScheduledTick.recorded("read-model-derivation-pass", scala.concurrent.duration.Duration(1, "minute"),
          play.api.Logger(getClass), ticks)(pass.advance())
        sweeper.pruneOrphans()
        repository.failing.set(true)
        (1 to 48).foreach(_ => slice())
        withClue("a pass that could not read every row has not re-projected the corpus: ") {
          marker.current shouldBe Some("an-older-derivation")
        }
        ticks.completedRuns.size should be < 48

        repository.failing.set(false)
        sweeper.pruneOrphans()
        val before = ticks.completedRuns.size
        (1 to 48).foreach(_ => slice())
        ticks.completedRuns.size shouldBe before + 48
        staleCards(rm) shouldBe 0
        marker.current shouldBe Some(ReadModelDerivation.current.value)
      }
    }
  }

  "a marker that cannot be read" should "start no pass until a later sweep can read it" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"))
    marker.unreadable.set(true)
    val (boot, sweeper, pass) = booted(repository, rm, marker)

    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()
        val writesAfterSweep = rm.movieUpserts.size
        (1 to 48).foreach(_ => pass.advance())
        withClue("an unreadable marker is not a missing one — no pass on a failed read: ") {
          rm.movieUpserts.size shouldBe writesAfterSweep
        }

        marker.unreadable.set(false)
        sweeper.pruneOrphans()
        (1 to 48).foreach(_ => pass.advance())
        staleCards(rm) shouldBe 0
        marker.current shouldBe Some(ReadModelDerivation.current.value)
      }
    }
  }

  /** Counts the two by-id reads a pass can make; the slots-only one returns the row without its
   *  showtimes, as `MongoMovieRepository` does when it skips the `screenings` read. */
  private class ReadCountingMovieRepository extends InMemoryMovieRepository(normalizer = titleNormalizer) {
    val wholeReads = new AtomicInteger(0)
    val slotsOnlyReads = new AtomicInteger(0)
    override def findByIdChecked(id: models.FilmId)(using services.evidence.LatestTitleYear) = { wholeReads.addAndGet(1); super.findByIdChecked(id) }
    override def findByIdWithSlotsChecked(id: models.FilmId)(using services.evidence.LatestTitleYear) = {
      slotsOnlyReads.addAndGet(1)
      super.findByIdChecked(id).map(r => r.copy(record = r.record.copy(data = r.record.data.view.mapValues(_.copy(showtimes = Nil)).toMap)))
    }
    def resetCounts(): Unit = { wholeReads.set(0); slotsOnlyReads.set(0) }
  }

  private def history(scopeOfLatest: DerivationScope) =
    Seq(Derivation(DerivationVersion("an-older-derivation"), DerivationScope.Full), Derivation(DerivationVersion("this-code"), scopeOfLatest))

  // THE READ THIS SAVES: a derivation that moved only what a card shows (the 2026-09-24 poster
  // change: 58 rows, poster alone) re-projects the cards off the slots-only read. A whole-row read
  // also pulls every showtime from `screenings` — 260 of the US corpus's 341 MB — which no card reads.
  "a pass owed only for card fields" should "read every row slots-only, rewrite the stale cards, and leave the screenings alone" in {
    val repository = new ReadCountingMovieRepository
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"))
    val (boot, sweeper, pass) = booted(repository, rm, marker, history = history(DerivationScope.Cards))
    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()   // arms the pass; its own content slice may repair a row or two
        val screeningsBefore = rm.findAllScreenings().toSet
        val screeningWrites  = rm.screeningUpserts.size
        repository.resetCounts()

        (1 to 48).foreach(_ => pass.advance())

        repository.slotsOnlyReads.get shouldBe Films.size
        repository.wholeReads.get shouldBe 0
        staleCards(rm) shouldBe 0
        rm.findAllScreenings().toSet shouldBe screeningsBefore
        rm.screeningUpserts.size shouldBe screeningWrites
        marker.current shouldBe Some("this-code")
      }
    }
  }

  "a pass owed for more than card fields" should "read every row whole" in {
    val repository = new ReadCountingMovieRepository
    val rm         = derivedByOldCode(repository)
    val (boot, sweeper, pass) = booted(repository, rm, new InMemoryReadModelDerivationMarker(Some("an-older-derivation")),
                            history = history(DerivationScope.Full))
    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()
        repository.resetCounts()

        (1 to 48).foreach(_ => pass.advance())

        repository.wholeReads.get shouldBe Films.size
        repository.slotsOnlyReads.get shouldBe 0
        staleCards(rm) shouldBe 0
      }
    }
  }

  // A pass takes ~8 minutes and starts ~5 after boot; on 2026-09-26 deploys ten minutes apart
  // restarted one version's pass on every worker three times before one finished.
  "a pass a previous process got part-way through" should "resume at the slice it had reached, not start over" in {
    val repository = new ReadCountingMovieRepository
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"),
                                                           Some(DerivationProgress(DerivationVersion("this-code"), 30)))
    val (boot, sweeper, pass) = booted(repository, rm, marker, history = history(DerivationScope.Full))
    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()
        repository.resetCounts()

        pass.advance()
        marker.currentProgress shouldBe Some(DerivationProgress(DerivationVersion("this-code"), 31))
        (31 until 48).foreach(_ => pass.advance())

        marker.current shouldBe Some("this-code")
        val laterRows = repository.findAll().count(row => SweptProjection.contentSliceOf(row.id) >= 30)
        repository.wholeReads.get shouldBe laterRows
      }
    }
  }

  it should "start from the first slice when the progress was for another version" in {
    val repository = new ReadCountingMovieRepository
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"),
                                                           Some(DerivationProgress(DerivationVersion("an-abandoned-version"), 30)))
    val (boot, sweeper, pass) = booted(repository, rm, marker, history = history(DerivationScope.Full))
    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()

        (1 to 18).foreach(_ => pass.advance())
        marker.current shouldBe Some("an-older-derivation")
        marker.currentProgress shouldBe Some(DerivationProgress(DerivationVersion("this-code"), 18))
      }
    }
  }

  // A pass for "this-code" stopped at slice 30; the deploy was rolled back to the older code, whose
  // change-stream projections rewrote cards in slices before 30 under ITS derivation; then the roll
  // forward. Resuming at 30 would leave those cards on the older derivation until the rolling
  // content check — so a boot that finds its own version recorded voids any other pass's progress.
  it should "start over after a rollback to the recorded version's code, whose projections the progress does not cover" in {
    val repository = new ReadCountingMovieRepository
    val rm         = derivedByOldCode(repository)
    val marker     = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"),
                                                           Some(DerivationProgress(DerivationVersion("this-code"), 30)))
    val (rolledBack, rolledBackSweeper, _) = booted(repository, rm, marker, history = history(DerivationScope.Full).take(1))
    rolledBackSweeper.pruneOrphans()   // the older code finds its own version recorded: nothing owed
    rolledBack.stop()

    val (rolledForward, rolledForwardSweeper, rolledForwardPass) = booted(repository, rm, marker, history = history(DerivationScope.Full))
    thePoint {
      afterwards(rolledForward.stop()) {
        rolledForwardSweeper.pruneOrphans()
        repository.resetCounts()
        (1 to 48).foreach(_ => rolledForwardPass.advance())

        repository.wholeReads.get shouldBe Films.size
        marker.current shouldBe Some("this-code")
      }
    }
  }

  "a pass that could not read a row" should "stop recording progress, so a restart re-reads from the slice that missed it" in {
    val (repository, rm, marker) = readableOldCorpus()
    val (boot, sweeper, pass) = booted(repository, rm, marker, history = history(DerivationScope.Full))
    thePoint {
      afterwards(boot.stop()) {
        sweeper.pruneOrphans()
        val firstSliceWithARow = repository.findAll().map(row => SweptProjection.contentSliceOf(row.id)).min

        repository.failing.set(true)
        (1 to 48).foreach(_ => pass.advance())

        marker.currentProgress.map(_.nextSlice).getOrElse(0) should be <= firstSliceWithARow
        marker.current shouldBe Some("an-older-derivation")
      }
    }
  }

  // A card published by an expired hold carries `shareCardPending` until its share card lands; the
  // next projection through `gate` clears it and tells the ledger. The cards-only pass once filled
  // the share card in by itself and kept the flag, so a card with its image still read as pending.
  "a cards-only pass over a card published pending" should "clear the flag once its share card has landed, as a projection does" in {
    val repository = new ReadCountingMovieRepository
    val rm         = derivedByOldCode(repository)
    val pending    = rm.findAllMovies().head._id
    rm.upsertMovie(rm.findAllMovies().find(_._id == pending).get.copy(shareCardPending = true))
    val landed     = scala.collection.mutable.Buffer.empty[CardId]
    val ledger     = new ShareCardLedger {
      def current(movie: ResolvedMovie): Option[String]          = Option.when(movie._id == pending)("/cards/landed.png")
      def readyToPublish(movie: ResolvedMovie): Boolean          = true
      def requestFirstCard(movie: ResolvedMovie, until: java.time.Instant): Unit = ()
      def onPendingCardLanded(filmId: CardId): Unit              = landed += filmId
      def onProjected(movie: ResolvedMovie): Unit = ()
      def onUnscreened(movie: ResolvedMovie): Unit = ()
      def onRetired(filmId: CardId): Unit                        = ()
    }
    val marker    = new InMemoryReadModelDerivationMarker(Some("an-older-derivation"))
    val projector = ReadModelProjector(repository, rm, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, shareCardGate = new ShareCardGate(ledger, settings.ShareCardFirstHold(ShareCardGate.DefaultFirstCardHold)))
    val projectorBoot = new ReadModelBoot(projector, ReadModelProjectorFixtures.scheduler())
    thePoint {
      afterwards(projectorBoot.stop()) {
        val pass      = new ReadModelDerivationPass(derivationMarker = marker, derivationHistory = history(DerivationScope.Cards))
        val sweeper   = ReadModelSweeper(projector.projection, derivationPass = Some(pass))
        projectorBoot.start(sweeper)
        sweeper.pruneOrphans()
        (1 to 48).foreach(_ => pass.advance())

        val card = rm.findAllMovies().find(_._id == pending).get
        card.shareCard shouldBe Some("/cards/landed.png")
        card.shareCardPending shouldBe false
        landed.toSeq shouldBe Seq(pending)
      }
    }
  }
}
