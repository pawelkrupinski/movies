package services

import org.mongodb.scala.MongoClient
import scala.concurrent.duration.*
import UptimeSync.StoredBucket
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint
import tools.SpecCleanup.afterwards

class UptimeMonitorSpec extends AnyFlatSpec with Matchers {
  /** Another process's write of one of `service`'s buckets, as the poller reads it: no durations. */
  private def external(monitor: UptimeMonitor, service: String, at: Long, successes: Int, failures: Int = 0, zeroes: Int = 0, errors: Seq[String] = Seq.empty,
                       fallback: Boolean = false, thin: Boolean = false): Unit =
    monitor.sync.applyExternalUpdate(StoredBucket(service, at, successes, failures, zeroes, 0L, 0, errors, fallback = fallback, thin = thin))

  /** A monitor with a listener counting what it is told, and the bucket another process writes now. */
  private final class Heard {
    val monitor       = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val timestamp     = UptimeMonitor.bucketTimestamp(specClock.millis())
    var notifications = 0
    monitor.addListener((_, _) => notifications += 1)
  }

  // Every monitor here buckets at one fixed instant, so a bucket a test writes is the one it reads.
  private val specClock = java.time.Clock.fixed(java.time.Instant.parse("2026-06-01T10:00:00Z"), java.time.ZoneOffset.UTC)

  // A db handle whose MongoClient has been closed. Any write against it throws
  // `IllegalStateException: state should be: open` synchronously at .subscribe
  // — no network needed — exactly as happens to in-flight scrapers when Play
  // hot-reloads (or prod shuts down) and closes the old client out from under
  // them. The throw escapes the .subscribe(onError) guard, so it must be caught
  // by the upsert itself, not delivered to the subscriber.
  private def closedClientDb = {
    val client = MongoClient("mongodb://127.0.0.1:1")
    val db     = client.getDatabase("uptime-test")
    client.close()
    db
  }

  "UptimeMonitor" should "record successes and failures for a service" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB")
    monitor.recordSuccess("TMDB")
    monitor.recordFailure("TMDB", "IOException: timeout")

    val history = monitor.history("TMDB")
    thePoint {
      history should have size 1
      history.head.successes shouldBe 2
      history.head.failures shouldBe 1
    }
  }

  // `recentStatuses` is the cheap classification input the /uptime page reads
  // instead of building every service's 96-slot bar series — see the method's own
  // note for the OOM that motivated it.
  "recentStatuses" should "return the newest buckets' verdicts, oldest→newest, capped at the limit" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val base = UptimeMonitor.bucketTimestamp(specClock.millis())
    val step = UptimeMonitor.BucketDurationMs
    // Oldest → newest: green, zero, red, red.
    thePoint {
      external(monitor, "Kino", base - 3 * step, successes = 1, failures = 0, zeroes = 0, Seq.empty)
      external(monitor, "Kino", base - 2 * step, successes = 0, failures = 0, zeroes = 1, Seq.empty)
      external(monitor, "Kino", base - 1 * step, successes = 0, failures = 1, zeroes = 0, Seq.empty)
      external(monitor, "Kino", base,            successes = 0, failures = 1, zeroes = 0, Seq.empty)

      monitor.recentStatuses("Kino", 3) shouldBe Seq("zero", "red", "red")
      monitor.recentStatuses("Kino", 10) shouldBe Seq("green", "zero", "red", "red")
    }
  }

  it should "skip a bucket that recorded nothing, so an idle slot never counts as a verdict" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val base = UptimeMonitor.bucketTimestamp(specClock.millis())
    val step = UptimeMonitor.BucketDurationMs
    thePoint {
      external(monitor, "Kino", base - step, successes = 1, failures = 0, zeroes = 0, Seq.empty)
      external(monitor, "Kino", base,        successes = 0, failures = 0, zeroes = 0, Seq.empty)

      monitor.recentStatuses("Kino", 3) shouldBe Seq("green")
    }
  }

  it should "be empty for a service that has never been recorded" in {
    thePoint {
      new UptimeMonitor(clock = specClock, sleep = _ => ()).recentStatuses("Nope", 3) shouldBe empty
    }
  }

  it should "return empty history for unknown service" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    thePoint {
      monitor.history("nonexistent") shouldBe empty
    }
  }

  "average latency" should "be the mean of timed successful calls (1h and total)" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB", 100L)
    monitor.recordSuccess("TMDB", 300L)
    thePoint {
      monitor.averageMs1h("TMDB", specClock.instant()) shouldBe Some(200L)
      monitor.averageMsTotal("TMDB") shouldBe Some(200L)
    }
  }

  it should "window the 1h average on the caller's instant, not on a clock read of its own" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB", 100L)
    thePoint {
      monitor.averageMs1h("TMDB", specClock.instant().plusSeconds(30 * 60)) shouldBe Some(100L)
      monitor.averageMs1h("TMDB", specClock.instant().plusSeconds(2 * 60 * 60)) shouldBe None
      monitor.averageMsTotal("TMDB") shouldBe Some(100L)
    }
  }

  it should "be None when no call has been timed" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB")            // untimed
    thePoint {
      monitor.averageMs1h("TMDB", specClock.instant()) shouldBe None
      monitor.averageMsTotal("TMDB") shouldBe None
      monitor.averageMs1h("never-seen", specClock.instant()) shouldBe None
    }
  }

  it should "not let untimed successes drag the average toward zero" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB", 200L)
    monitor.recordSuccess("TMDB")            // untimed — must not count as 0ms
    monitor.recordSuccess("TMDB", 400L)
    // mean of the two TIMED calls (200, 400), not (200, 0, 400)
    thePoint {
      monitor.averageMsTotal("TMDB") shouldBe Some(300L)
      monitor.history("TMDB").head.successes shouldBe 3   // all three still count as successes
    }
  }

  it should "track services independently" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB")
    monitor.recordFailure("IMDb", "ConnectException: refused")

    thePoint {
      monitor.services shouldBe Set("TMDB", "IMDb")
      monitor.history("TMDB").head.successes shouldBe 1
      monitor.history("TMDB").head.failures shouldBe 0
      monitor.history("IMDb").head.successes shouldBe 0
      monitor.history("IMDb").head.failures shouldBe 1
    }
  }

  it should "store error messages on failure" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordFailure("TMDB", "IOException: Connection refused")
    monitor.recordFailure("TMDB", "HTTP 503 for GET https://api.themoviedb.org")

    val errors = monitor.history("TMDB").head.errors
    thePoint {
      errors should have size 2
      errors.head shouldBe "IOException: Connection refused"
      errors(1) shouldBe "HTTP 503 for GET https://api.themoviedb.org"
    }
  }

  it should "cap errors at MaxErrorsPerBucket" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    (1 to 20).foreach(i => monitor.recordFailure("TMDB", s"error $i"))

    thePoint {
      monitor.history("TMDB").head.errors should have size UptimeMonitor.MaxErrorsPerBucket
      monitor.history("TMDB").head.failures shouldBe 20
    }
  }

  it should "not store errors on success" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB")

    thePoint {
      monitor.history("TMDB").head.errors shouldBe empty
    }
  }

  it should "not let a closed-client Mongo write break recording or flushing" in {
    val monitor = new UptimeMonitor(Some(closedClientDb), clock = specClock, sleep = _ => ())

    // record* is now pure in-memory; the batched flush is the Mongo write. A
    // closed client throws IllegalStateException synchronously at `.subscribe`
    // inside the flush — that must be caught, and the in-memory bucket must
    // update regardless.
    noException should be thrownBy {
      monitor.recordSuccess("Kino Rialto")
      monitor.recordFailure("Kino Rialto", "TimeoutException: boom")
      monitor.flushNow()
    }

    val history = monitor.history("Kino Rialto").head
    thePoint {
      history.successes shouldBe 1
      history.failures shouldBe 1
    }
  }

  "the flush tick" should "not complete a flush whose write threw" in {
    val monitor = new UptimeMonitor(Some(closedClientDb), clock = specClock, sleep = _ => ())
    val ticks   = new tools.RecordingTickRecorder
    monitor.recordSuccess("Kino Rialto")
    tools.ScheduledTick.recorded("uptime-flush", 10.seconds, play.api.Logger(getClass), ticks)(monitor.flushNow())
    thePoint {
      ticks.completedRuns shouldBe empty
    }
  }

  it should "not complete the flush after one whose asynchronous write failed" in {
    // No server: the write is accepted, and fails in its subscriber once server selection times out.
    val client  = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=100&connectTimeoutMS=100")
    val monitor = new UptimeMonitor(Some(client.getDatabase("uptime-test")), clock = specClock, sleep = _ => ())
    val ticks   = new tools.RecordingTickRecorder
    // Until a write's failure has landed: the flush after it is not completed.
    afterwards(client.close()) {
      thePoint {
        tools.Eventually.eventually {
          val before = ticks.completedRuns.size
          monitor.recordSuccess("Kino Rialto")
          tools.ScheduledTick.recorded("uptime-flush", 10.seconds, play.api.Logger(getClass), ticks)(monitor.flushNow())
          ticks.completedRuns should have size before.toLong
        }
      }
    }
  }

  // Batched persistence (the fix for the /uptime change-stream overload): record*
  // only touches memory + marks the bucket dirty; the flusher coalesces a
  // bucket's many records into ONE write of its CUMULATIVE counts, so the serving
  // app's change-stream load is bounded by the flush cadence, not the fetch rate.
  "batched flushing" should "coalesce a bucket's records into one cumulative write and clear dirty" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB", 100L)
    monitor.recordSuccess("TMDB", 300L)
    monitor.recordFailure("TMDB", "boom")

    val first = monitor.drainDirty()
    first should have size 1
    val w = first.head
    w.service shouldBe "TMDB"
    w.successes shouldBe 2
    w.failures shouldBe 1
    w.durationSumMs shouldBe 400L
    w.durationCount shouldBe 2
    w.errors shouldBe List("boom")

    // Nothing new recorded → the drain cleared dirty → nothing to flush.
    monitor.drainDirty() shouldBe empty

    // A further record re-dirties the bucket; the next flush carries the
    // CUMULATIVE total, not just the delta.
    monitor.recordSuccess("TMDB")
    val second = monitor.drainDirty()
    thePoint {
      second should have size 1
      second.head.successes shouldBe 3
    }
  }

  // Regression for the read/write split: the worker records all the scraper +
  // enrichment metrics and writes them to the shared `uptimeBuckets` collection.
  // The web process serving /uptime POLLS that collection and merges each
  // snapshot via applyExternalUpdate, firing its SSE listeners — otherwise the
  // page froze at the last web-boot snapshot.
  "an external (worker) bucket update" should "surface in history, averages, services and fire listeners" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    var notified: List[String] = Nil
    monitor.addListener((s, _) => notified = s :: notified)

    val timestamp = UptimeMonitor.bucketTimestamp(specClock.millis())
    monitor.sync.applyExternalUpdate(StoredBucket("TMDB", timestamp,
      successes = 7, failures = 2, zeroes = 1, durationSumMs = 1400L, durationCount = 7, errors = Seq("HTTP 503")))

    val h = monitor.history("TMDB")
    thePoint {
      h should have size 1
      h.head.successes shouldBe 7
      h.head.failures shouldBe 2
      h.head.zeroes shouldBe 1
      h.head.errors shouldBe Seq("HTTP 503")
      monitor.averageMsTotal("TMDB") shouldBe Some(200L)
      monitor.services should contain ("TMDB")
      notified should contain ("TMDB")
    }
  }

  // The change stream delivers the full post-image, which carries CUMULATIVE
  // counts for the bucket. Applying it must REPLACE the bucket, not add — else
  // re-delivery (driver resume) or the web app's own echoed writes double-count.
  it should "replace (not add to) the bucket's counts when applied repeatedly" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val timestamp = UptimeMonitor.bucketTimestamp(specClock.millis())
    thePoint {
      external(monitor, "IMDb", timestamp, successes = 3)
      external(monitor, "IMDb", timestamp, successes = 5, failures = 1, errors = Seq("boom"))

      monitor.history("IMDb").head.successes shouldBe 5
      monitor.history("IMDb").head.failures shouldBe 1
      monitor.history("IMDb").head.errors shouldBe Seq("boom")
    }
  }

  // The poller re-reads the recently-changeable buckets every interval, so the
  // same bucket value is applied over and over. Re-applying an unchanged value
  // must NOT fire listeners — otherwise every poll would spam the /uptime SSE
  // with ~one event per bucket regardless of activity.
  it should "fire listeners only when the applied snapshot actually changed" in {
    val heard = new Heard; import heard.*

    thePoint {
      external(monitor, "RT", timestamp, successes = 4)
      notifications shouldBe 1
      // Same snapshot again (next poll, no new worker activity) → no listener fire.
      external(monitor, "RT", timestamp, successes = 4)
      notifications shouldBe 1
      // A real change (worker recorded more) → fires.
      external(monitor, "RT", timestamp, successes = 5)
      notifications shouldBe 2
      // A change confined to the zeroes dimension also counts as a change → fires.
      external(monitor, "RT", timestamp, successes = 5, zeroes = 1)
      notifications shouldBe 3
    }
  }

  // The poll must NOT re-read the whole 24h collection every interval — that
  // unbounded find() dominated the serving box's CPU once the scraper (hence
  // bucket) count grew. Writes only ever hit the current slot, so the poll is
  // bounded to recently-changeable buckets via a `{bucket: {$gte}}` filter.
  "the poll query" should "fetch only buckets within the lookback window, not the whole collection" in {
    val now = 1700000000000L
    val filterDocument = UptimeSync.pollFilter(now).toBsonDocument()

    // A regression to find()/an empty filter would scan the whole collection.
    thePoint {
      filterDocument.isEmpty shouldBe false
      filterDocument.getDocument("bucket").getDateTime("$gte").getValue shouldBe (now - UptimeMonitor.PollLookbackMs)
    }
  }

  // Boot hydrate must load only the displayed window, not the whole collection
  // via an unbounded find(). An unbounded scan with a tight timeout is what
  // stranded the serving process with no history when Mongo was slow at boot.
  "the hydrate query" should "bound to the displayed window, not scan the whole collection" in {
    val now = 1700000000000L
    val filterDocument = UptimeSync.hydrateFilter(now).toBsonDocument()

    thePoint {
      filterDocument.isEmpty shouldBe false
      filterDocument.getDocument("bucket").getDateTime("$gte").getValue shouldBe
        (UptimeMonitor.bucketTimestamp(now) - UptimeMonitor.MaxBuckets.toLong * UptimeMonitor.BucketDurationMs)
    }
  }

  // Bucket granularity is 15 minutes: two records up to 14 min apart share a
  // bucket, and the retained window stays 24h (MaxBuckets * BucketDurationMs).
  "bucket granularity" should "span 15 minutes and keep a 24h retained window" in {
    val b0 = UptimeMonitor.bucketTimestamp(1700000000000L)
    thePoint {
      UptimeMonitor.bucketTimestamp(b0 + 14 * 60 * 1000L) shouldBe b0
      UptimeMonitor.bucketTimestamp(b0 + 15 * 60 * 1000L) shouldBe (b0 + 15 * 60 * 1000L)
      UptimeMonitor.MaxBuckets.toLong * UptimeMonitor.BucketDurationMs shouldBe 24L * 60 * 60 * 1000L
    }
  }

  // The persisted-bucket TTL must outlive the 24h display window by exactly one
  // bucket (15 min) so the OLDEST slot the /uptime page renders isn't expired out
  // from under it mid-window. Guards against the TTL drifting back to a flat 24h
  // or MaxBuckets changing without the TTL following.
  "the bucket TTL" should "outlive the 24h display window by one bucket (24h15m)" in {
    thePoint {
      UptimeMonitor.BucketTtlSeconds shouldBe (UptimeMonitor.MaxBuckets + 1).toLong * (UptimeMonitor.BucketDurationMs / 1000L)
      UptimeMonitor.BucketTtlSeconds shouldBe (24L * 60 * 60) + (15 * 60) // 87300s
    }
  }

  // Per-service tags are a generic per-row label channel (the /uptime client
  // markers ride it). Without Mongo, tagService stores in memory and the snapshot
  // reflects it; an empty set clears the row.
  "service tags" should "round-trip per service in memory and be cleared by an empty set" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.tagService("Kino Rialto", Set("custom:RialtoClient"))
    monitor.tagService("Helios Posnania", Set("shared:HeliosClient"))

    monitor.serviceTagsSnapshot()("Kino Rialto")    shouldBe Set("custom:RialtoClient")
    monitor.serviceTagsSnapshot()("Helios Posnania") shouldBe Set("shared:HeliosClient")

    monitor.tagService("Kino Rialto", Set.empty)
    thePoint {
      monitor.serviceTagsSnapshot()("Kino Rialto") shouldBe Set.empty
    }
  }

  // THE WRITE THIS SKIPS WAS THE DATABASE'S LARGEST SINGLE COST. `tagService` is called
  // once per cinema per scrape cycle with tags that are static config, so ~8,300 upserts
  // per country per cycle re-asserted values that were already there — 35,882 of 35,883
  // slow tag updates in a two-day window reported `nModified: 0`, and every one of them
  // had to scan the whole collection to find the row it then did not change.
  //
  // Asserted through the RETURN VALUE rather than by counting Mongo writes: the decision
  // is made from the in-memory map, so it is testable without a database, and that is the
  // whole point — the guard needs no read.
  "tagService" should "write only when the tags actually changed" in {
    val monitor = new UptimeMonitor(tier = UptimeTier.Owner, clock = specClock, sleep = _ => ())
    thePoint {
      withClue("a service this process has never tagged must be written — that first write " +
               "is what reconciles a tag changed while the process was down: ") {
        monitor.tagService("Kino Nowe", Set("custom:NoweClient")) shouldBe true
      }
      withClue("re-asserting the same tags is the once-per-scrape-cycle no-op: ") {
        monitor.tagService("Kino Nowe", Set("custom:NoweClient")) shouldBe false
        monitor.tagService("Kino Nowe", Set("custom:NoweClient")) shouldBe false
      }
      withClue("a genuine retag must still write: ") {
        monitor.tagService("Kino Nowe", Set("shared:HeliosClient")) shouldBe true
      }
      withClue("clearing the tags is a change like any other: ") {
        monitor.tagService("Kino Nowe", Set.empty) shouldBe true
        monitor.tagService("Kino Nowe", Set.empty) shouldBe false
      }
      // …and the skip must not desync the in-memory view the page renders from.
      monitor.serviceTagsSnapshot()("Kino Nowe") shouldBe Set.empty
    }
  }

  // `loadTags` is an UNFILTERED read of the whole uptimeServiceTags collection —
  // 2,687 documents for Poland alone (measured 2026-07-18). Riding the 10s bucket
  // poll made that ~8,640 reloads/day × 2,687 documents on each of the 4 web
  // machines for data that changes only when a cinema is (re)tagged. The tag
  // reload must therefore have its OWN, much slower period; the bucket poll must
  // stay at 10s.
  "the tag reload" should "run on its own slow cadence, not the 10s bucket poll" in {
    val collection = closedClientDb.getCollection("uptimeServiceTags")
    val monitor = new UptimeMonitor(tier = UptimeTier.Surfacing(), clock = specClock, sleep = _ => ())
    val schedule = monitor.backgroundSchedule(Some(collection), Some(collection))

    val tagJob  = schedule.find(_.name == "reload-tags").getOrElse(fail("no tag-reload job scheduled"))
    val pollJob = schedule.find(_.name == "poll-buckets").getOrElse(fail("no bucket-poll job scheduled"))

    thePoint {
      pollJob.periodMs shouldBe UptimeMonitor.PollIntervalMs      // unchanged: 10s
      tagJob.periodMs  shouldBe UptimeMonitor.TagReloadIntervalMs
      tagJob.periodMs  shouldBe 5 * 60 * 1000L
      tagJob.periodMs  should be > pollJob.periodMs
    }
  }

  "the reader's poll and tag reload" should "not complete a run whose read failed" in {
    val collection = closedClientDb.getCollection("uptimeServiceTags")
    val monitor = new UptimeMonitor(tier = UptimeTier.Surfacing(), clock = specClock, sleep = _ => ())
    val runs = monitor.backgroundSchedule(Some(collection), Some(collection))
      .filter(job => job.name == "poll-buckets" || job.name == "reload-tags")
    thePoint {
      runs.map(job => job.name -> job.task()) shouldBe Seq("poll-buckets" -> tools.TickRun.Incomplete, "reload-tags" -> tools.TickRun.Incomplete)
    }
  }

  it should "schedule the interval it was constructed with" in {
    val collection = closedClientDb.getCollection("uptimeServiceTags")
    val monitor = new UptimeMonitor(tier = UptimeTier.Surfacing(tagReloadIntervalMs = 1234L), clock = specClock, sleep = _ => ())

    thePoint {
      monitor.backgroundSchedule(Some(collection), Some(collection))
        .find(_.name == "reload-tags").map(_.periodMs) shouldBe Some(1234L)
    }
  }

  // The worker (UptimeTier.Owner) only writes — nothing reads its
  // map — so it must schedule neither the bucket poll nor the tag reload.
  it should "not be scheduled at all on the writer (worker) side" in {
    val collection = closedClientDb.getCollection("uptimeServiceTags")
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    thePoint {
      monitor.backgroundSchedule(Some(collection), Some(collection)).map(_.name) shouldBe Seq("flush")
    }
  }

  "BucketSnapshot.status" should "be green when all succeed" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 5, failures = 0, zeroes = 0, Seq.empty).status shouldBe "green"
    }
  }

  it should "be red when all fail" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 0, failures = 3, zeroes = 0, Seq("err")).status shouldBe "red"
    }
  }

  it should "be yellow when mixed" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 2, failures = 1, zeroes = 0, Seq("err")).status shouldBe "yellow"
    }
  }

  it should "be empty when no data" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 0, failures = 0, zeroes = 0, Seq.empty).status shouldBe "empty"
    }
  }

  it should "be zero when only empty-handed calls, no failures and no successes" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 0, failures = 0, zeroes = 2, Seq.empty).status shouldBe "zero"
    }
  }

  it should "stay green when a real success and an empty call share a slot" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 1, failures = 0, zeroes = 1, Seq.empty).status shouldBe "green"
    }
  }

  it should "be yellow when a failure and an empty call share a slot" in {
    thePoint {
      UptimeMonitor.BucketSnapshot(0, successes = 0, failures = 1, zeroes = 1, Seq("err")).status shouldBe "yellow"
    }
  }

  "recordEmpty" should "increment the zeroes dimension and surface a zero-status bucket" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordEmpty("svc", 42L)
    val bucket = monitor.history("svc").head
    thePoint {
      bucket.zeroes    shouldBe 1
      bucket.successes shouldBe 0
      bucket.failures  shouldBe 0
      bucket.status    shouldBe "zero"
      // The empty round-trip still timed, so its latency feeds the average.
      monitor.averageMsTotal("svc") shouldBe Some(42L)
    }
  }

  // A scrape the Filmweb fallback served counts as a success (the user got
  // showtimes — green bar) but also marks the bucket `fallback`, so the /uptime
  // page can flag the bar "served via Filmweb" instead of a plain green.
  "recordFallbackSuccess" should "count as a success, mark the bucket fallback, and stay green" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordFallbackSuccess("Kino Praha", 55L)
    val bucket = monitor.history("Kino Praha").head
    thePoint {
      bucket.successes shouldBe 1
      bucket.failures  shouldBe 0
      bucket.fallback  shouldBe true
      bucket.status    shouldBe "green"
      monitor.averageMsTotal("Kino Praha") shouldBe Some(55L)
    }
  }

  it should "carry the fallback flag into the flushed BucketWrite" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordFallbackSuccess("Kino Praha", 30L)
    val w = monitor.drainDirty().head
    thePoint {
      w.successes shouldBe 1
      w.fallback  shouldBe true
    }
  }

  it should "leave fallback false for an ordinary (non-fallback) success" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("TMDB", 10L)
    thePoint {
      monitor.history("TMDB").head.fallback shouldBe false
      monitor.drainDirty().head.fallback    shouldBe false
    }
  }

  // A green scrape with nothing in the next 72 hours (see NearTermProgramme) is
  // still a success, but the bucket carries `thin` so /uptime can mark the bar.
  // The /uptime classifier reads a thin green bucket as its own keyword, so three
  // thin scrapes in a row can be pulled into their own triage section.
  "recentStatuses" should "report a thin green bucket as \"thin\"" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("Kino Polonez", 20L, thin = services.ListingThinness.Thin)
    thePoint {
      monitor.recentStatuses("Kino Polonez", 3) shouldBe Seq("thin")
    }
  }

  "recordSuccess with thin" should "stay green, mark the bucket thin, and carry it into the flushed write" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("Kino Polonez", 20L, thin = services.ListingThinness.Thin)
    val bucket = monitor.history("Kino Polonez").head
    thePoint {
      bucket.status shouldBe "green"
      bucket.thin   shouldBe true
      monitor.drainDirty().head.thin shouldBe true
    }
  }

  it should "leave thin false for an ordinary success" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    monitor.recordSuccess("Kino Polonez", 20L)
    thePoint {
      monitor.history("Kino Polonez").head.thin shouldBe false
    }
  }

  "an external bucket update" should "propagate the thin flag and fire listeners when it flips" in {
    val heard = new Heard; import heard.*
    thePoint {
      external(monitor, "Kino Polonez", timestamp, successes = 1, thin = true)
      monitor.history("Kino Polonez").head.thin shouldBe true
      external(monitor, "Kino Polonez", timestamp, successes = 1)
      monitor.history("Kino Polonez").head.thin shouldBe false
      notifications shouldBe 2
    }
  }

  // The web process learns a cinema is on Filmweb fallback only via the worker's
  // bucket write it polls — so the flag must survive applyExternalUpdate, and a
  // flip in the flag must be treated as a change so the /uptime SSE updates.
  "an external bucket update" should "propagate the fallback flag and fire listeners when it flips" in {
    val heard = new Heard; import heard.*

    thePoint {
      external(monitor, "Kino Praha", timestamp, successes = 2, fallback = true)
      monitor.history("Kino Praha").head.fallback shouldBe true
      notifications shouldBe 1

      // Same counts, fallback flipped off (primary recovered) — the flag change
      // alone must register as a change and fire.
      external(monitor, "Kino Praha", timestamp, successes = 2)
      monitor.history("Kino Praha").head.fallback shouldBe false
      notifications shouldBe 2
    }
  }

  // ── recentTotals: the Prometheus exposition's read path ─────────────────────
  //
  // `/metrics` is scraped every 30 seconds and the US registers one service per
  // venue (5,031), so this is the hottest roster-sized read in the process. The
  // tests below pin both halves of what it owes: the same sums the old
  // history-then-filter spelling produced, and a fraction of its allocation.

  "recentTotals" should "sum only the buckets at or after the cutoff, per service" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val base = UptimeMonitor.bucketTimestamp(specClock.millis())
    val step = UptimeMonitor.BucketDurationMs
    external(monitor, "Residential proxy", base - 4 * step, successes = 99, failures = 99, zeroes = 99, Seq.empty)
    external(monitor, "Residential proxy", base - 1 * step, successes = 0,  failures = 12, zeroes = 1, Seq("boom"))
    external(monitor, "Residential proxy", base,            successes = 1,  failures = 3,  zeroes = 0, Seq.empty)
    external(monitor, "TMDB",              base,            successes = 7,  failures = 0,  zeroes = 0, Seq.empty)

    val totals = monitor.recentTotals(base - 2 * step).toMap

    thePoint {
      totals("Residential proxy") shouldBe UptimeMonitor.RecentTotals(successes = 1, failures = 15, zeroes = 1)
      totals("TMDB")              shouldBe UptimeMonitor.RecentTotals(successes = 7, failures = 0,  zeroes = 0)
    }
  }

  // THE 2026-09-24 FLAP. `/metrics` hands in `now - 30min`, which almost never
  // lands on a bucket boundary. Keying the tail on it raw dropped the bucket the
  // cutoff falls INSIDE, whole, the instant its start slipped past the cutoff — so
  // the "30-minute" window really held 15 to 30 minutes of data, and every quarter
  // hour it lost half its history at once. During the Decodo outage that dropped
  // UK's worst quarter (697 failures, 0 successes) at 20:15:30Z, the proxy ratio
  // fell from 0.74 to 0.42 for one scrape, and ResidentialProxyFailing
  // RESOLVED for UK and US mid-outage, then re-fired 15 minutes later.
  it should "count the bucket the cutoff falls inside, so the window never shrinks below its span" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val base = UptimeMonitor.bucketTimestamp(specClock.millis())
    val step = UptimeMonitor.BucketDurationMs
    external(monitor, "Residential proxy", base - 3 * step, successes = 50, failures = 50, zeroes = 0, Seq.empty)
    external(monitor, "Residential proxy", base - 2 * step, successes = 0,  failures = 697, zeroes = 0, Seq("Tunnel failed, got: 503"))
    external(monitor, "Residential proxy", base - 1 * step, successes = 335, failures = 239, zeroes = 0, Seq.empty)

    // 30 seconds past the (base - 2*step) boundary: that bucket still holds 14.5
    // minutes of the window; the one before it ended before the cutoff.
    val totals = monitor.recentTotals(base - 2 * step + 30 * 1000L).toMap

    thePoint {
      totals("Residential proxy") shouldBe UptimeMonitor.RecentTotals(successes = 335, failures = 936, zeroes = 0)
    }
  }

  // A gauge that disappears when a service goes quiet reads as "no data" to an
  // alert that needs to see the zero — so a service whose every bucket predates
  // the window still gets a row.
  it should "still emit a service whose buckets all fall outside the window" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val base = UptimeMonitor.bucketTimestamp(specClock.millis())
    monitor.sync.applyExternalUpdate(StoredBucket("Quiet cinema", base - 10 * UptimeMonitor.BucketDurationMs,
      successes = 5, failures = 5, zeroes = 5, 0L, 0, Seq.empty))

    thePoint {
      monitor.recentTotals(base) shouldBe Seq("Quiet cinema" -> UptimeMonitor.RecentTotals(0, 0, 0))
    }
  }

  /** Heap allocated by `work` on this thread. HotSpot-only; the suite runs on
   *  Adoptium everywhere (CI and dev), so an unmeasurable JVM is a real failure. */
  private def allocatedBytes(work: => Any): Long = {
    tools.ThreadAllocation.supported shouldBe true
    tools.ThreadAllocation.of(work)._2
  }

  // THE OOM THIS METHOD EXISTS FOR. `MetricsController` used to build
  // `services.map(s => s -> history(s)).toMap`, which materialises all 96 of every
  // service's slots INCLUDING their error strings — on a US-sized roster that is
  // ~484k objects every 30 seconds, and `web-us` crash-looped roughly hourly on it.
  // Assert against the old spelling rather than an absolute byte count, so the
  // bound calibrates itself to whatever the JVM and collections cost today.
  it should "allocate an order of magnitude less than materialising every service's history" in {
    val monitor = new UptimeMonitor(clock = specClock, sleep = _ => ())
    val base = UptimeMonitor.bucketTimestamp(specClock.millis())
    val step = UptimeMonitor.BucketDurationMs
    val services = (1 to 1000).map(i => s"Cinema $i")
    services.foreach { service =>
      (0 until UptimeMonitor.MaxBuckets).foreach { slot =>
        monitor.sync.applyExternalUpdate(StoredBucket(service, base - slot * step,
          successes = 3, failures = 1, zeroes = 0, 0L, 0, Seq("connect timed out", "certificate_expired")))
      }
    }
    val cutoff = base - 2 * step

    // Warm both paths so classloading and JIT setup do not land in the measurement.
    monitor.services.iterator.map(service => service -> monitor.history(service)).toMap
    monitor.recentTotals(cutoff)

    val viaHistory = allocatedBytes(monitor.services.iterator.map(service => service -> monitor.history(service)).toMap)
    val viaTotals  = allocatedBytes(monitor.recentTotals(cutoff))

    thePoint {
      withClue(s"history=${viaHistory / 1024}KiB totals=${viaTotals / 1024}KiB: ") {
        viaTotals should be < viaHistory / 10
      }
    }
  }
}
