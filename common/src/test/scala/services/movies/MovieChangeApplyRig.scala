package services.movies

import java.time.Instant

import scala.concurrent.duration.DurationInt

import models.{FilmId, MovieRecord, StoredMovieRecord}
import tools.{ChangeStreamLiveness, ManualScheduler, MutableClock, ReadOutcome}

/** A [[MovieChangeApply]] on stepped clocks and schedulers: its debounce and its re-read retries advance only when a spec
 *  says so, and what it re-reads is the spec's `reread`. `request` is one event of `cursor`, arriving now. */
final class MovieChangeApplyRig(
    reread:     FilmId => ReadOutcome[StoredMovieRecord] = id => ReadOutcome.Answered(MovieChangeApplyRig.film(id)),
    debounce:   Option[MovieChangeStream.Debounce]       = Some(MovieChangeStream.Debounce(quiet = 30.seconds, cap = 2.minutes)),
    readVenues: Option[(FilmId, Set[models.Cinema]) => Option[VenueSlots]] = None) {
  val livenessClock = new MutableClock(Instant.EPOCH)
  val liveness      = ChangeStreamLiveness.opened(livenessClock)
  val clock         = new MutableClock(Instant.EPOCH)
  val scheduler     = new ManualScheduler(clock)
  val retries       = new ManualScheduler(clock)
  val apply = new MovieChangeApply(
    fanout              = new ChangeStreamFanout[MovieChangeApply.Delivery, MovieChangeApply.VenueDelivery]("apply-rig"),
    reread              = reread,
    fence               = new FilmWriteFence(),
    liveness            = liveness,
    changeStreamMetrics = ChangeStreamMetrics.noop,
    changeDemandWindow  = ChangeStreamDemand.DefaultWindow,
    clock               = clock,
    rereadRetryMillis   = 20L,
    debounce            = debounce,
    readVenues          = readVenues,
    debounceScheduler   = () => scheduler,
    retryScheduler      = () => retries)
  val demand = new ChangeStreamDemand(ChangeStreamDemand.DefaultWindow)

  def request(film: String, ack: () => Unit, venue: Option[models.Cinema] = None, cursor: String = ChangeStreamLiveness.Movies): Boolean =
    apply.request(FilmId(film), MovieChangeApply.Delivered(cursor, demand, ack), debounced = true, now = clock.instant().toEpochMilli, venue = venue)

  /** Every apply queued so far has run. */
  def settled(): Boolean = apply.awaitQueuedApplies()

  def close(): Unit = { apply.stopRetries(); apply.drainForClose() }
}

object MovieChangeApplyRig {
  def film(id: FilmId): StoredMovieRecord = StoredMovieRecord(id.value, None, MovieRecord(), id = id)
}
