package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{ListingLedger, TitleMergedChunks}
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

/** An [[OriginChunkedClient]] whose films hang off one category page of the site, named by its path (a Monad box office's film
 *  category, a Digitickets portal's Films category): the category's page, through [[filmPaths]], is the plan, and each film page,
 *  through [[film]], a chunk of its own. */
abstract class CategoryChunkedClient(
  source:                 HttpFetch,
  origin:                 String,
  protected val category: String,
  venue:                  Cinema,
  clock:                  () => Instant
) extends OriginChunkedClient(source, origin, venue, clock) {

  def planChunks()(using ListingLedger): Seq[String] = filmPaths(page(category))

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] = film(page(path), base + path).toSeq

  /** The film pages the category's page leads to, as paths of the site. */
  protected def filmPaths(categoryHtml: String): Seq[String]

  /** The film a page at `url` describes, with its screenings from the day this chunk was read; none when none is on sale. */
  protected def film(html: String, url: String): Option[CinemaMovie]
}
