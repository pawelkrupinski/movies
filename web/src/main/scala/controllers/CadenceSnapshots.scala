package controllers

import java.time.Instant

import scala.concurrent.{ExecutionContext, Future}

import services.cadence.CadenceReport

/** The rating cadence report read from one country's [[DebugStack]] snapshots ([[CadenceController]]'s page). */
object CadenceSnapshots {

  /** The per-(rating source, film) cadence report, its films named from the corpus-listing snapshot `/debug` renders,
   *  and the mirror badge of the OLDER of the two snapshots' stamps at `now`: the page is as behind as its stalest half.
   *  The two reads run side by side, and the report completes when both have: no thread waits on them. */
  def report(stack: DebugStack, now: Instant)(using ExecutionContext): Future[(Seq[CadenceReport.Group], Option[MirrorFreshness.Age])] =
    Future(stack.ratingCadence()).zip(Future(stack.listing())).map { case (records, listing) =>
      (CadenceReport.build(records.value, tmdbId => listing.value.titleByTmdb.get(tmdbId)),
        Seq(records, listing).minBy(_.mirrorNewest.getOrElse(Instant.MAX)).mirrorAge(now))
    }
}
