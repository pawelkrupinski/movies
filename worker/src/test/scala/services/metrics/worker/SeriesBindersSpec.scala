package services.metrics.worker

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.ReadModelProjectionMetrics.{MetadataOutcome, ProjectTrigger, SweepWork, UnlistedFate}
import services.tasks.{QueueSnapshot, WorkerTaskMetrics}
import tools.ChangeStreamLiveness

import java.time.Instant
import ratchets.testsupport.ThePoint.thePoint

/** The per-country binders each record onto the shared series under their own country label: what a scrape of the
 *  worker's registry shows once the corpus writers, the three change-stream cursors and the read-model projector
 *  report. Covers existing behaviour; no production change. */
class SeriesBindersSpec extends AnyFlatSpec with Matchers {

  private val now = Instant.parse("2026-06-19T10:00:00Z")

  private def series() = new WorkerTaskMetrics.Series(poolSize = 1, countryCodes = Seq("pl", "uk"), registry = new PrometheusRegistry())

  private def scrape(s: WorkerTaskMetrics.Series): String =
    s.scrape(Seq(WorkerTaskMetrics.CountryQueueSample("pl", QueueSnapshot(Map.empty, Nil), ChangeStreamLiveness.unwatched(_root_.tools.SpecClock.Pinned))), now)

  /** The value of the one sample of `metric` carrying every label fragment, 0 when none is drawn. */
  private def sample(text: String, metric: String, fragments: String*): Double =
    text.linesIterator.filter(l => l.startsWith(metric + "{") && fragments.forall(l.contains)).map(_.split(' ').last.toDouble).toList match {
      case Seq(only) => only
      case other     => fail(s"expected one $metric sample with $fragments, got $other")
    }

  "CorpusSeriesBinder" should "count the corpus writes and the screenings cursor under its own country only" in {
    val s = series()
    val binder = new CorpusSeriesBinder("pl", s.corpusWrites, s.changeStreams)

    binder.recordRehydrate(changedUpserts = 3, deletes = 2)
    binder.recordGuardVerdict("depth", "reject")
    binder.recordWriteSkipped("breadth")
    binder.recordDecodeFailure("movies")
    binder.recordChangeEvent("insert")
    binder.recordWrite("written", 4)
    binder.recordWrite("unchanged", 0)
    binder.recordCoalescedChange()
    val out = scrape(s)

    sample(out, "kinowo_worker_cache_rehydrate_changes_total", """country="pl"""", """kind="changed"""") shouldBe 3.0
    sample(out, "kinowo_worker_cache_rehydrate_changes_total", """country="pl"""", """kind="deleted"""") shouldBe 2.0
    sample(out, "kinowo_worker_scrape_guard_verdicts_total", """country="pl"""", """guard="depth"""", """verdict="reject"""") shouldBe 1.0
    sample(out, "kinowo_worker_scrape_write_skipped_total", """country="pl"""", """reason="breadth"""") shouldBe 1.0
    sample(out, "kinowo_worker_decode_failures_total", """country="pl"""", """collection="movies"""") shouldBe 1.0
    sample(out, "kinowo_worker_screenings_change_events_total", """country="pl"""", """op="insert"""") shouldBe 1.0
    sample(out, "kinowo_worker_screenings_writes_total", """country="pl"""", """outcome="written"""") shouldBe 4.0
    sample(out, "kinowo_worker_screenings_writes_total", """country="pl"""", """outcome="unchanged"""") shouldBe 0.0
    sample(out, "kinowo_worker_screenings_coalesced_changes_total", """country="pl"""") shouldBe 1.0
    thePoint {
      sample(out, "kinowo_worker_screenings_coalesced_changes_total", """country="uk"""") shouldBe 0.0
    }
  }

  it should "route the movies cursor's and the slots cursor's ports to their own counters" in {
    val s = series()
    val binder = new CorpusSeriesBinder("pl", s.corpusWrites, s.changeStreams)

    binder.movies.recordEvent("update")
    binder.movies.recordUpdateKind("rating")
    binder.movies.recordCoalescedChange()
    binder.movies.recordApply("cache", "applied")
    binder.movies.recordVenueDecline("retired")
    binder.slots.recordChangeEvent("delete")
    binder.slots.recordCoalescedChange()
    val out = scrape(s)

    sample(out, "kinowo_worker_movie_change_events_total", """country="pl"""", """op="update"""") shouldBe 1.0
    sample(out, "kinowo_worker_movie_change_update_kinds_total", """country="pl"""", """kind="rating"""") shouldBe 1.0
    sample(out, "kinowo_worker_movie_coalesced_changes_total", """country="pl"""") shouldBe 1.0
    sample(out, "kinowo_worker_change_apply_total", """country="pl"""", """path="cache"""", """reason="applied"""") shouldBe 1.0
    sample(out, "kinowo_worker_venue_apply_declines_total", """country="pl"""", """reason="retired"""") shouldBe 1.0
    sample(out, "kinowo_worker_movie_slots_change_events_total", """country="pl"""", """op="delete"""") shouldBe 1.0
    thePoint {
      sample(out, "kinowo_worker_movie_slots_coalesced_changes_total", """country="pl"""") shouldBe 1.0
    }
  }

  "ReadModelSeriesBinder" should "count each projector report under its own country" in {
    val s = series()
    val binder = new ReadModelSeriesBinder("pl", s.readModel)

    binder.recordWrite("films", "upsert", 5)
    binder.recordFilmPruned("no-screenings", 2)
    binder.recordCardRetired("withdrawn")
    binder.recordDrift("stale", 3)
    binder.recordUnlistedVenues(4, UnlistedFate.Withheld)
    binder.recordCatchUp(6)
    binder.recordHeal("boot", 7)
    binder.recordCardWrite(Set("poster"))
    binder.recordProject(ProjectTrigger.Stream, wallSeconds = 1.5, cpuSeconds = 0.5)
    binder.recordWriteBurst(ProjectTrigger.Stream, 0.25)
    binder.recordMetadataProjection(ProjectTrigger.Heal, MetadataOutcome.Reused)
    binder.recordVenueProjection(rebuilt = 1, reused = 9)
    binder.recordReconcileSweep("films", SweepWork.DidWork)
    val out = scrape(s)

    sample(out, "kinowo_worker_readmodel_writes_total", """country="pl"""", """target="films"""", """op="upsert"""") shouldBe 5.0
    sample(out, "kinowo_worker_readmodel_unlisted_venues_total", """country="pl"""", """withheld""") shouldBe 4.0
    sample(out, "kinowo_worker_readmodel_catchup_rows_total", """country="pl"""") shouldBe 6.0
    sample(out, "kinowo_worker_readmodel_heals_total", """country="pl"""", """trigger="boot"""") shouldBe 7.0
    sample(out, "kinowo_worker_readmodel_project_cpu_seconds_total", """country="pl"""") shouldBe 0.5
    sample(out, "kinowo_worker_readmodel_venue_projections_total", """country="pl"""", """outcome="reused"""") shouldBe 9.0
    thePoint {
      sample(out, "kinowo_worker_readmodel_venue_projections_total", """country="pl"""", """outcome="rebuilt"""") shouldBe 1.0
    }
  }
}
