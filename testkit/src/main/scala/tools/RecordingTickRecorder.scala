package tools

import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*

/** A [[TickRecorder]] that keeps every completion it is told of, for a spec to read: which loop runs counted as done. */
final class RecordingTickRecorder extends TickRecorder {
  private val completions = new java.util.concurrent.ConcurrentLinkedQueue[(String, FiniteDuration, java.time.Instant)]

  def started(tick: String, interval: FiniteDuration, firstRunIn: FiniteDuration): Unit = ()
  def completed(tick: String, interval: FiniteDuration, at: java.time.Instant): Unit = { completions.add((tick, interval, at)); () }

  def now(): java.time.Instant = java.time.Instant.EPOCH

  /** Every completion so far, oldest first. */
  def completedRuns: Seq[(String, FiniteDuration)] = completions.asScala.map((tick, interval, _) => tick -> interval).toList

  /** The instant each completion was stamped with, oldest first. */
  def completedAt: Seq[java.time.Instant] = completions.asScala.map(_._3).toList
}
