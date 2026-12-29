package services.metrics.worker

import java.lang.management.ManagementFactory
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import java.util.concurrent.TimeUnit
import javax.management.ObjectName

import scala.concurrent.duration.*
import scala.util.Try

import io.prometheus.metrics.core.metrics.Gauge
import io.prometheus.metrics.model.registry.PrometheusRegistry
import play.api.Logging
import scala.util.control.NonFatal

/**
 * Periodic JVM native-memory + vitals sampler, on the SAME registry/`/metrics`
 * endpoint as [[WorkerTaskMetrics]] / [[WorkerCorpusMetrics]].
 *
 * WHY THIS EXISTS: the worker self-exits ~every 5-6h with a JVM-internal
 * NON-heap OOM (`exit_code=3`, `oom_killed=false`, no heap dump). A 2026-07-09
 * probe ruled out heap/thread/CodeCache/Metaspace/direct leaks — what grows is
 * ~100 MB of NATIVE memory per JVM life that is INVISIBLE to the standard
 * `jvm_memory_*` pool metrics. This sampler makes that visible:
 *
 *   - `kinowo_worker_native_memory_bytes{category=…}` — committed bytes per
 *     HotSpot NMT category (Thread / Code / GC / Metaspace / Internal / Class /
 *     Arena Chunk / …). Chart it against `process_resident_memory_bytes` to see
 *     which native bucket climbs toward the next OOM, and alert on it.
 *   - `kinowo_worker_process_rss_bytes` — the process RSS from
 *     `/proc/self/status` (VmRSS), and `kinowo_worker_native_offbook_gap_bytes`
 *     — the derived `RSS − NMT-committed` gap. The 2026-07-09 probe found EVERY
 *     NMT category flat for a whole 5 h life while RSS climbed ~26 MB/hr, so the
 *     grower is OFF the NMT books (glibc malloc retention / fragmentation in the
 *     C-heap). This gap gauge is the primary signal for that off-book climb.
 *   - a compact `VITALS …` log line to `/data/logs` (heap / nonheap / threads /
 *     native-committed + RSS + off-book gap + the top categories) so the
 *     pre-death trend SURVIVES a restart even when the Grafana / `kubectl logs`
 *     windows don't.
 *
 * Native memory is read in-process via the HotSpot DiagnosticCommand MBean's
 * `vmNativeMemory("summary")` (no `jcmd` needed — the box is JRE-only). It
 * requires `-XX:NativeMemoryTracking=summary` (set in each worker overlay's
 * JAVA_OPTS). If NMT is off the command returns a "not enabled" string, the
 * parser yields no categories, the category and gap gauges stay at their seeded 0 (RSS is still
 * published) — it never throws.
 */
class JvmVitalsSampler(
  registry:       PrometheusRegistry,
  sampleInterval: FiniteDuration  = JvmVitalsSampler.DefaultSampleInterval,
  readNmtSummary: () => String    = JvmVitalsSampler.readNmtSummaryViaMBean,
  readProcessStatus: () => String    = JvmVitalsSampler.readProcessSelfStatus,
  // The thread it samples on, built by the root (`threadPools.scheduler("worker-jvm-vitals")`): building the sampler starts
  // none (CLAUDE.md, "No IO at construction"); [[stop]] shuts it.
  scheduler:      java.util.concurrent.ScheduledExecutorService
) extends Logging {
  import JvmVitalsSampler.*

  private val nativeMemory = Gauge.builder()
    .name(Name)
    .help("Committed native memory in bytes per HotSpot NMT category (Thread/Code/GC/Metaspace/Internal/Class/…). Requires -XX:NativeMemoryTracking=summary. Surfaces the native growth behind the worker's non-heap OOM restarts, which is invisible to the jvm_memory_* pools.")
    .labelNames("category")
    .register(registry)

  // Process RSS (from /proc/self/status VmRSS) and the derived RSS − NMT-committed
  // gap — the off-book (glibc malloc retention/fragmentation) growth that no NMT
  // category or jvm_memory_* pool captures. This gap is where the OOM grower lives.
  private val processRss = Gauge.builder()
    .name(RssName)
    .help("Process resident set size in bytes (from /proc/self/status VmRSS). Chart against kinowo_worker_native_memory_bytes-sum to expose the off-book native climb behind the worker's non-heap OOM restarts.")
    .register(registry)

  private val offbookGap = Gauge.builder()
    .name(GapName)
    .help("RSS − total NMT-committed bytes: native memory NOT on the NMT books (glibc malloc retention/fragmentation in the C-heap). This is the region that climbs ~26 MB/hr toward each ~5 h non-heap OOM while every NMT category stays flat.")
    .register(registry)

  // Materialize the common categories at 0 so the panel has series from boot.
  SeedCategories.foreach(c => nativeMemory.labelValues(c).set(0.0))
  processRss.set(0.0)
  offbookGap.set(0.0)

  // The samples taken: the first by `start`'s caller, the rest by the scheduler's thread.
  private val tick = new java.util.concurrent.atomic.AtomicLong(0L)

  /** Read NMT, publish per-category committed bytes, and (every `LogEveryTicks`
   *  ticks) emit the durable VITALS line. Throws a reading's failure after publishing the rest ([[start]] logs it). */
  def sample(): Unit = {
    val nmt       = Try(readNmtSummary())
    val status    = Try(readProcessStatus())
    val committed = parseCommittedByCategory(nmt.getOrElse(""))
    committed.foreach { case (category, bytes) => nativeMemory.labelValues(category).set(bytes.toDouble) }
    val rss = parseVmRssBytes(status.getOrElse(""))
    rss.foreach(r => processRss.set(r.toDouble))
    offbookBytes(committed, rss).foreach(gap => offbookGap.set(gap.toDouble))
    if tick.getAndIncrement() % LogEveryTicks == 0 then logger.info(vitalsLine(committed, rss))
    // Each reading is published first, so one that failed costs only its own gauges; the tick's handler says the failure.
    nmt.failed.toOption.orElse(status.failed.toOption).foreach[Unit](failure => throw failure)
  }

  def start(): Unit = {
    val _ = Try(sample()).recover { case NonFatal(e) => logger.warn(s"worker-jvm-vitals initial sample failed: ${e.getMessage}") }
    scheduler.scheduleAtFixedRate(
      () => { val _ = Try(sample()).recover { case NonFatal(e) => logger.warn(s"worker-jvm-vitals sample tick failed: ${e.getMessage}") } },
      sampleInterval.toSeconds, sampleInterval.toSeconds, TimeUnit.SECONDS)
    ()
  }

  def stop(): Unit = scheduler.shutdown()
}

object JvmVitalsSampler {
  val Name    = "kinowo_worker_native_memory_bytes"
  val RssName = "kinowo_worker_process_rss_bytes"
  val GapName = "kinowo_worker_native_offbook_gap_bytes"

  /** 60 s: high enough resolution to catch a native climb within a ~1 h flare,
   *  cheap (one MBean call). The VITALS log is throttled to 1-in-5 ticks so it
   *  doesn't spam the pod's logs. */
  val DefaultSampleInterval: FiniteDuration = 60.seconds
  val LogEveryTicks: Long = 5 // log the VITALS line every 5th sample (~5 min)

  /** The stable HotSpot NMT categories, seeded at 0 so Grafana has no boot gap.
   *  Extra categories a given JVM reports are still published on first sample. */
  val SeedCategories: Seq[String] = Seq(
    "Java Heap", "Class", "Thread", "Code", "GC", "Compiler", "Internal", "Other",
    "Symbol", "Native Memory Tracking", "Arena Chunk", "Metaspace")

  // "-                    Thread (reserved=59815KB, committed=59815KB)"
  // "-        Shared class space (reserved=16384KB, committed=12944KB, readonly=0KB)"
  private val CategoryLine = """-\s*(\S.*?)\s*\(reserved=\d+KB,\s*committed=(\d+)KB""".r

  // "VmRSS:    812345 kB" — resident set size in /proc/self/status. Match VmRSS
  // specifically (not VmHWM/VmData/VmSize), anchored at line start.
  private val VmRssLine = """(?m)^VmRSS:\s+(\d+)\s+kB""".r

  /** Parse committed BYTES per category from an NMT `summary` dump. Pure — feed a
   *  captured summary string. Empty when NMT is disabled (no matching lines). */
  def parseCommittedByCategory(nmt: String): Map[String, Long] =
    // Groups 1 and 2 are mandatory in `CategoryLine`, never null.
    CategoryLine.findAllMatchIn(nmt).map(m => m.group(1).nn.trim -> m.group(2).nn.toLong * 1024L).toMap

  /** Parse process RSS in BYTES from a `/proc/self/status` blob (VmRSS, kB→bytes).
   *  Pure. None when absent (non-Linux, or the field is missing). */
  def parseVmRssBytes(procStatus: String): Option[Long] =
    // The group is mandatory in `VmRssLine`, never null.
    VmRssLine.findFirstMatchIn(procStatus).map(_.group(1).nn.toLong * 1024L)

  /** RSS − the NMT-committed total, when both are known. With no NMT categories (NMT off, or its read
   *  failed) nothing is on the books and the difference would be the whole RSS, not an off-book climb. */
  def offbookBytes(committedByCategory: Map[String, Long], rssBytes: Option[Long]): Option[Long] =
    rssBytes.filter(_ => committedByCategory.nonEmpty).map(_ - committedByCategory.values.sum)

  /** One durable log line: uptime + heap/nonheap + threads + native total + RSS +
   *  off-book gap + top native categories by committed size. */
  def vitalsLine(committedByCategory: Map[String, Long], rssBytes: Option[Long]): String = {
    val mb            = ManagementFactory.getMemoryMXBean
    val heapMb        = mb.getHeapMemoryUsage.getUsed / MB
    val nonHeapMb     = mb.getNonHeapMemoryUsage.getUsed / MB
    val threads       = ManagementFactory.getThreadMXBean.getThreadCount
    val uptimeMin     = ManagementFactory.getRuntimeMXBean.getUptime / 60000
    val nativeTotal   = committedByCategory.values.sum
    val rssStr        = rssBytes.map(r => s"${r / MB}m").getOrElse("n/a")
    val gapStr        = offbookBytes(committedByCategory, rssBytes).map(gap => s"${gap / MB}m").getOrElse("n/a")
    val top = committedByCategory.toSeq.sortBy(-_._2).take(4)
      .map { case (c, b) => s"$c=${b / MB}m" }.mkString(" ")
    s"VITALS uptime=${uptimeMin}m heap=${heapMb}m nonheap=${nonHeapMb}m threads=$threads " +
      s"nativeCommitted=${nativeTotal / MB}m rss=$rssStr offbook=$gapStr [$top]"
  }

  private val MB = 1024L * 1024L

  /** Read `/proc/self/status` (Linux). Returns "" off Linux or on any error — the
   *  RSS gauges then stay at their seeded 0 and the sampler never throws. */
  def readProcessSelfStatus(): String =
    tools.FileRead.of(new String(Files.readAllBytes(Paths.get("/proc/self/status")), StandardCharsets.UTF_8)).getOrElse("")

  /** Invoke the HotSpot DiagnosticCommand MBean's `vmNativeMemory summary`
   *  in-process (equivalent to `jcmd <pid> VM.native_memory summary`). */
  def readNmtSummaryViaMBean(): String = {
    val server = ManagementFactory.getPlatformMBeanServer
    val name   = new ObjectName("com.sun.management:type=DiagnosticCommand")
    Option[AnyRef](server.invoke(
      name, "vmNativeMemory",
      Array[Object](Array[String]("summary")),
      Array[String]("[Ljava.lang.String;")
    )).collect { case summary: String => summary }.getOrElse("") // the diagnostic command answers a String
  }
}
