package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{ChunkedCinemaScraper, ListingLedger, SlotsToMovies}
import tools.HttpFetch

/**
 * One cinema on the CINEsync booking platform, read off its own site (`data/uk/roster.json` primary `cinesync`, the
 * site's origin, e.g. `https://www.oxfordcinema.co.uk`). The platform's API answers 403 to a plain fetch, but each site
 * renders its films' JSON-LD ([[CinesyncParser]]): the sitemap names every film page, and a film page lists EVERY
 * screening of the film on sale, event cinema months ahead included (Lumiere Romford to 2027-09-05, 2026-12-03). So the
 * programme is the sitemap and one request per film page (Oxford 9, Fakenham 12, Lumiere 158): never a request per day,
 * and no day is cut but by the horizon ([[services.cinemas.common.ScrapeHorizon]]). The site's what's-on pages are
 * client-rendered, and the sitemap is the only complete film list a plain fetch reaches.
 *
 * A film page takes 2-3 s to render, so Lumiere's 158 pages outlast a scrape's 45 s budget: the scrape is CHUNKED, the
 * sitemap the plan and each film page a chunk of its own, each reading the clock once for the day its screenings are cut from.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class CinesyncClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteReads(source, origin) with ChunkedCinemaScraper {

  val cinema: Cinema = venue

  def planChunks()(using ListingLedger): Seq[String] = CinesyncParser.moviePaths(page("/sitemap.xml"))

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] =
    CinesyncParser.film(page(path), base + path, cinema, LocalDate.ofInstant(clock(), TimeZones.UnitedKingdom)).toSeq

  /** One film per title: a venue's duplicate pages of one film (a "copy") are told once. */
  override def reduceChunks(chunks: Map[String, Seq[CinemaMovie]]): Seq[CinemaMovie] =
    SlotsToMovies.mergeMovies(chunks.toSeq.sortBy(_._1).flatMap(_._2), _.movie.title)
}
