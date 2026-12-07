package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.TitleMergedChunks
import tools.HttpFetch

/** A venue's own site read in chunks (a plan, then one request per film page), one film per title; each chunk reads the
 *  clock once for the day its screenings are cut from. */
abstract class OriginChunkedClient(
  source:              HttpFetch,
  origin:              String,
  override val cinema: Cinema,
  now:                 () => Instant
) extends OriginSiteReads(source, origin) with TitleMergedChunks {

  protected def today: LocalDate = LocalDate.ofInstant(now(), TimeZones.UnitedKingdom)
}
