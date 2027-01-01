package services.metrics.worker

import services.metrics.{ExpositionSamples, PrometheusExposition}
import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/**
 * Locks the native-memory census the worker exposes for diagnosing its
 * non-heap OOM restarts: `kinowo_worker_native_memory_bytes{category=…}`,
 * parsed from the HotSpot NMT `summary` dump. The parser is the load-bearing
 * piece (an NMT format drift would silently zero the gauge), so it is tested
 * against a real captured dump.
 */
class JvmVitalsSamplerSpec extends AnyFlatSpec with Matchers {

  /** A scheduler no test steps: a sampler built over it samples only when a test calls `sample`. */
  private def idle = new tools.ManualScheduler(new tools.MutableClock(java.time.Instant.EPOCH))

  // Boot order (CLAUDE.md, "No IO at construction"): the root builds the sampler with the metrics, and only its
  // `start()` -- a boot step -- reads the process and arms the tick, on the scheduler the root handed it.
  "a JvmVitalsSampler" should "read nothing and arm nothing until it is started, then sample on its scheduler's ticks" in {
    val clock     = new tools.MutableClock(java.time.Instant.EPOCH)
    val scheduler = new tools.ManualScheduler(clock)
    val reads     = new java.util.concurrent.atomic.AtomicInteger
    val sampler   = new JvmVitalsSampler(new PrometheusRegistry(), readNmtSummary = () => { reads.incrementAndGet(); "" },
      readProcessStatus = () => "", scheduler = scheduler)
    scheduler.advance(java.time.Duration.ofMinutes(3))
    reads.get shouldBe 0
    sampler.start()
    reads.get shouldBe 1
    scheduler.advance(java.time.Duration.ofMinutes(1))
    thePoint {
      reads.get shouldBe 2
    }
  }

  // A real `jcmd VM.native_memory summary` dump (trimmed), incl. a multi-word
  // category (Native Memory Tracking) and the extra ", readonly=…KB" field
  // (Shared class space) — the two shapes most likely to trip a naive parser.
  private val nmtSummary =
    """Native Memory Tracking:
      |
      |Total: reserved=11351974KB, committed=734355KB
      |
      |-                 Java Heap (reserved=9437184KB, committed=598016KB)
      |-                    Thread (reserved=59815KB, committed=59815KB)
      |-                      Code (reserved=248071KB, committed=8727KB)
      |-                        GC (reserved=240698KB, committed=68058KB)
      |-                 Metaspace (reserved=65593KB, committed=11193KB)
      |-    Native Memory Tracking (reserved=1036KB, committed=1036KB)
      |-        Shared class space (reserved=16384KB, committed=12944KB, readonly=0KB)
      |""".stripMargin

  // A trimmed real `/proc/self/status` blob. Includes the sibling Vm* fields
  // (VmHWM/VmData/VmSize) most likely to trip a parser that matches too loosely —
  // only VmRSS is the resident-set gauge we want.
  private val procStatus =
    """Name:	java
      |State:	S (sleeping)
      |VmPeak:	 2410960 kB
      |VmSize:	 2400000 kB
      |VmHWM:	  900000 kB
      |VmRSS:	  812345 kB
      |VmData:	 1700000 kB
      |Threads:	88
      |""".stripMargin

  "parseCommittedByCategory" should "read committed KB→bytes for each category" in {
    val m = JvmVitalsSampler.parseCommittedByCategory(nmtSummary)
    m("Thread")    shouldBe 59815L * 1024
    m("Code")      shouldBe 8727L * 1024
    m("GC")        shouldBe 68058L * 1024
    m("Metaspace") shouldBe 11193L * 1024
    m("Java Heap") shouldBe 598016L * 1024
  }

  it should "handle multi-word categories and a trailing readonly field" in {
    val m = JvmVitalsSampler.parseCommittedByCategory(nmtSummary)
    m("Native Memory Tracking") shouldBe 1036L * 1024
    m("Shared class space")     shouldBe 12944L * 1024 // committed, not the readonly=0
  }

  "a disabled-NMT dump" should "yield no categories (never throw)" in {
    JvmVitalsSampler.parseCommittedByCategory(
      "Native memory tracking is not enabled") shouldBe empty
    JvmVitalsSampler.parseCommittedByCategory("") shouldBe empty
  }

  "parseVmRssBytes" should "read VmRSS kB→bytes, not a sibling Vm* field" in {
    JvmVitalsSampler.parseVmRssBytes(procStatus) shouldBe Some(812345L * 1024)
  }

  it should "yield None when VmRSS is absent (non-Linux/empty)" in {
    JvmVitalsSampler.parseVmRssBytes("") shouldBe None
    JvmVitalsSampler.parseVmRssBytes("Name:\tjava\nVmSize:\t100 kB\n") shouldBe None
  }

  "JvmVitalsSampler.sample" should "publish per-category committed bytes onto the registry" in {
    val registry = new PrometheusRegistry()
    val sampler  = new JvmVitalsSampler(
      registry, readNmtSummary = () => nmtSummary, readProcessStatus = () => procStatus, scheduler = idle)

    sampler.sample()
    val text = PrometheusExposition.render(registry)

    ExpositionSamples.sample(text, JvmVitalsSampler.Name, """category="Thread"""") shouldBe
      Some(59815.0 * 1024)
    ExpositionSamples.sample(text, JvmVitalsSampler.Name, """category="GC"""") shouldBe
      Some(68058.0 * 1024)
  }

  it should "publish RSS and the RSS − NMT-committed off-book gap" in {
    val registry = new PrometheusRegistry()
    val sampler  = new JvmVitalsSampler(
      registry, readNmtSummary = () => nmtSummary, readProcessStatus = () => procStatus, scheduler = idle)

    sampler.sample()
    val text = PrometheusExposition.render(registry)

    val committedSum = JvmVitalsSampler.parseCommittedByCategory(nmtSummary).values.sum
    ExpositionSamples.value(text, JvmVitalsSampler.RssName) shouldBe Some(812345.0 * 1024)
    ExpositionSamples.value(text, JvmVitalsSampler.GapName) shouldBe
      Some((812345L * 1024 - committedSum).toDouble)
  }

  // With NMT off (no -XX:NativeMemoryTracking, or the MBean call failing) nothing is on the books, and
  // RSS − 0 would publish the whole RSS as "off-book" native memory: a false leak signal.
  it should "leave the off-book gap unpublished when NMT reports no categories, while RSS still is" in {
    val registry = new PrometheusRegistry()
    val sampler  = new JvmVitalsSampler(
      registry, readNmtSummary = () => "Native memory tracking is not enabled", readProcessStatus = () => procStatus,
      scheduler = idle)

    sampler.sample()
    val text = PrometheusExposition.render(registry)

    ExpositionSamples.value(text, JvmVitalsSampler.RssName) shouldBe Some(812345.0 * 1024)
    ExpositionSamples.value(text, JvmVitalsSampler.GapName) shouldBe Some(0.0)
  }

  it should "publish what could be read, then raise the failure of the NMT read it could not make" in {
    val registry = new PrometheusRegistry()
    val sampler  = new JvmVitalsSampler(
      registry, readNmtSummary = () => throw new IllegalStateException("nmt down"), readProcessStatus = () => procStatus, scheduler = idle)

    val failure = the[IllegalStateException] thrownBy sampler.sample()

    failure.getMessage shouldBe "nmt down"
    ExpositionSamples.value(PrometheusExposition.render(registry), JvmVitalsSampler.RssName) shouldBe Some(812345.0 * 1024)
  }

  it should "seed the common categories at 0 before the first sample" in {
    val registry = new PrometheusRegistry()
    new JvmVitalsSampler(registry, readNmtSummary = () => "", scheduler = idle) // constructed, not sampled
    val text = PrometheusExposition.render(registry)

    JvmVitalsSampler.SeedCategories.foreach { c =>
      ExpositionSamples.sample(text, JvmVitalsSampler.Name, s"""category="$c"""") shouldBe Some(0.0)
    }
    ExpositionSamples.value(text, JvmVitalsSampler.RssName) shouldBe Some(0.0)
    ExpositionSamples.value(text, JvmVitalsSampler.GapName) shouldBe Some(0.0)
  }

  it should "keep sampling on its ticks after a reading failed, publishing the reading that still worked" in {
    val clock     = new tools.MutableClock(java.time.Instant.EPOCH)
    val scheduler = new tools.ManualScheduler(clock)
    val registry  = new PrometheusRegistry()
    val reads     = new java.util.concurrent.atomic.AtomicInteger
    val sampler   = new JvmVitalsSampler(registry,
      readNmtSummary = () => { reads.incrementAndGet(); throw new IllegalStateException("diagnostic command unavailable") },
      readProcessStatus = () => procStatus, scheduler = scheduler)

    sampler.start()
    scheduler.advance(java.time.Duration.ofMinutes(1))

    reads.get shouldBe 2
    thePoint {
      ExpositionSamples.value(PrometheusExposition.render(registry), JvmVitalsSampler.RssName) shouldBe Some(812345.0 * 1024)
    }
  }

  it should "stop sampling once stopped" in {
    val clock     = new tools.MutableClock(java.time.Instant.EPOCH)
    val scheduler = new tools.ManualScheduler(clock)
    val reads     = new java.util.concurrent.atomic.AtomicInteger
    val sampler   = new JvmVitalsSampler(new PrometheusRegistry(), readNmtSummary = () => { reads.incrementAndGet(); "" },
      readProcessStatus = () => "", scheduler = scheduler)
    sampler.start()

    sampler.stop()

    thePoint {
      scheduler.isShutdown shouldBe true
    }
  }

  "the process readers" should "answer the process's own status (empty off Linux) and the JVM's native-memory summary, or its 'not enabled' line" in {
    val status = JvmVitalsSampler.readProcessSelfStatus()

    (status.isEmpty || status.contains("VmRSS")) shouldBe true
    JvmVitalsSampler.readNmtSummaryViaMBean().toLowerCase(java.util.Locale.ROOT) should include ("native memory tracking")
  }
}
