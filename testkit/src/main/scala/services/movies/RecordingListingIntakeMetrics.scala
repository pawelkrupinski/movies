package services.movies

import java.util.concurrent.atomic.AtomicReference

/** A [[ListingIntakeMetrics]] that keeps every guard verdict and write skip it is sent. */
final class RecordingListingIntakeMetrics extends ListingIntakeMetrics {
  private val keptVerdicts = new AtomicReference(Vector.empty[(String, String)])
  private val keptSkips    = new AtomicReference(Vector.empty[String])
  def verdicts: Vector[(String, String)] = keptVerdicts.get()
  def skips:    Vector[String]           = keptSkips.get()
  def recordGuardVerdict(guard: String, verdict: String): Unit = { keptVerdicts.updateAndGet(_ :+ (guard -> verdict)); () }
  def recordWriteSkipped(reason: String): Unit                 = { keptSkips.updateAndGet(_ :+ reason); () }
}
