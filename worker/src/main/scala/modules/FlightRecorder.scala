package modules

import tools.LibraryEquality.given

import java.time.format.DateTimeFormatter
import java.time.{Clock, ZoneOffset}

import scala.concurrent.duration.FiniteDuration

import settings.HeapDumpDirectory

/** A profile of the running worker, on demand — what `/profile` starts. */
trait FlightRecorder {
  /** Start recording for `duration`, written when it ends; the file it will be, or why not. */
  def record(duration: FiniteDuration): Either[String, String]
}

/**
 * A Java Flight Recorder recording, with the JDK's `profile` settings (CPU samples, allocation
 * samples, locks, GC), into the heap-dump directory — the node's persisted volume, where it can be
 * copied off like a dump. The worker image is JRE-only, so nothing can attach from outside to start
 * one; this is the only way to see where a production worker's time and allocation go (a local
 * mirror reproduces one pass, not a busy worker's day).
 *
 * One recording at a time: a second is refused while the first runs.
 */
final class JfrFlightRecorder(dir: HeapDumpDirectory, clock: Clock) extends FlightRecorder {
  import JfrFlightRecorder.State
  // The recording asked for last: a caller claims the right to start one by compare-and-set from a state with none
  // running to `Starting`, so two `/profile` calls never both start, and nothing is held across the file work.
  private val state = new java.util.concurrent.atomic.AtomicReference[State](State.Idle)

  def record(duration: FiniteDuration): Either[String, String] = {
    val last = state.get()
    val busy = last match {
      case State.Starting       => true
      case State.Running(prior) => prior.getState == jdk.jfr.RecordingState.RUNNING
      case State.Idle           => false
    }
    if busy || !state.compareAndSet(last, State.Starting) then Left("a recording is already running")
    else {
      val begun = scala.util.Try(begin(duration))      // a failure to begin frees the claim, and is thrown on
      state.set(begun.fold(_ => State.Idle, State.Running(_)))
      begun.fold(throw _, recording => Right(recording.getDestination.toString))
    }
  }

  /** A `profile` recording of `duration` begun, written into the directory when it ends. */
  private def begin(duration: FiniteDuration): jdk.jfr.Recording = {
    java.nio.file.Files.createDirectories(dir.value)
    val stamp     = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss").withZone(ZoneOffset.UTC).format(clock.instant())
    val recording = new jdk.jfr.Recording(jdk.jfr.Configuration.getConfiguration("profile"))
    recording.setName("kinowo-worker-profile")
    recording.setToDisk(true)
    recording.setDestination(dir.value.resolve(s"profile-$stamp.jfr"))
    recording.setDuration(java.time.Duration.ofMillis(duration.toMillis))
    recording.start()
    recording
  }
}

object JfrFlightRecorder {
  /** Whether a recording is being started, or which one was started last. */
  private enum State {
    case Idle
    case Starting
    case Running(recording: jdk.jfr.Recording)
  }
}
