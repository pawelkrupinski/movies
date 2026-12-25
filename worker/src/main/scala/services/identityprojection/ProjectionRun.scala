package services.identityprojection

import models.{Cinema, ListingKey, StoredMovieRecord}
import services.identity.ProjectedListing
import services.identity.measures.Listing

/** One projection as it runs ([[IdentityProjection]]): what it read before resolving — the venues' listings, the stored
 *  films and, once, the clock (`at`) —, what it is run as, what set it off (`trigger`, [[ProjectionTriggers.next]], which
 *  its take-change lines name) and what the last projection left (`previous`): values each stage reads, none changes. */
private[services] final class ProjectionRun(val mode: IdentityProjection.Mode, val previous: ProjectionProgress,
                                            val venues: Seq[(Cinema, Seq[ProjectedListing])], val stored: Seq[StoredMovieRecord],
                                            val at: java.time.Instant, val trigger: String) {
  val listed: Int = venues.iterator.map(_._2.size).sum
  // the listings read, and by venue name: each worked out once, when first asked for
  lazy val read: Seq[Listing] = venues.flatMap(_._2).map(_.listing)
  lazy val byVenue: Seq[(String, Seq[ProjectedListing])] = venues.map { case (c, ls) => c.displayName -> ls }
  // built only when the agreement meets a decision it has not seen: a quiet tick builds none
  lazy val decided: Map[ListingKey, Listing] =
    venues.iterator.flatMap(_._2).map(projected => projected.listing.key -> projected.listing).toMap
}
