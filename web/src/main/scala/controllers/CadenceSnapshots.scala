package controllers

import java.time.Instant

import scala.concurrent.duration.DurationInt
import scala.concurrent.{Await, ExecutionContext, Future}

import services.cadence.CadenceReport

/** The rating cadence report read from one country's [[DebugStack]] snapshots ([[CadenceController]]'s page). */
object CadenceSnapshots {
  private val ReadTimeout = 70.seconds

  /** The per-(rating source, film) cadence report, its films named from the corpus-listing snapshot `/debug` renders,
   *  and the mirror badge of the OLDER of the two snapshots' stamps at `now`: the page is as behind as its stalest half.
   *  The two reads run side by side. */
  def report(stack: DebugStack, now: Instant)(using ExecutionContext): (Seq[CadenceReport.Group], Option[MirrorFreshness.Age]) = {
    val recordsFuture = Future(stack.ratingCadence())
    val listingFuture = Future(stack.listing())
    val (records, listing) = Await.result(recordsFuture.zip(listingFuture), ReadTimeout)
    (CadenceReport.build(records.value, tmdbId => listing.value.titleByTmdb.get(tmdbId)),
      Seq(records, listing).minBy(_.mirrorNewest.getOrElse(Instant.MAX)).mirrorAge(now))
  }
}
