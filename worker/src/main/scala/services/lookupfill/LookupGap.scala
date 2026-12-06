package services.lookupfill

import scala.util.control.NoStackTrace

/** Thrown for a gap -- a question its source could not answer yet (a venue page not read into venue_pages, a fill's ask
 *  with no budget left): the lookup reading it fails, which `TmdbIdentityLookups` reads as `Answer.Unknown`, never as
 *  an empty answer. */
final class LookupGap(query: String) extends RuntimeException(s"not answered: $query") with NoStackTrace
