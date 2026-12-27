package services.enrichment

import tools.Spaces.trimmed
import models.ImdbId
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

import services.titles.{TitleMatch, YearAgreement, YearWindow}
import tools.{HttpFetch, HttpRead, ReadOutcome, TextNormalization}
import tools.RegexText.rx

/**
 * Cinemeta (Stremio's public catalogue addon) as an IMDb-id resolver of last
 * resort in [[ImdbIdResolver]] — after IMDb suggestion, director, Wikidata
 * and OMDb have all abstained.
 *
 * Cinemeta is IMDb-KEYED: every catalogue entry's `id` IS the `tt…` imdb id, and
 * the search catalogue indexes a broad long tail (regional/foreign releases) that
 * IMDb's own suggestion endpoint and OMDb's English DB can miss. One GET:
 *
 *   GET https://v3-cinemeta.strem.io/catalog/movie/top/search=<title>.json
 *     → { "metas": [ { "id":"tt…", "name":"…", "releaseInfo":"2026", … }, … ] }
 *
 * Corroboration (same "never guess" bar as OMDb): a candidate binds only
 * when its name matches the query EXACTLY (deburred, case-folded), OR its name
 * contains/starts-with the query AND its `releaseInfo` year is within one of the
 * queried year. A bare fuzzy hit is refused so a wrong film can't get bound.
 * An empty `metas` is "no such film"; a read that failed — a 5xx, a body that is not
 * the catalogue's JSON — throws, so the resolver ladder knows it learned nothing.
 */
class CinemetaClient(http: HttpFetch) {
  import CinemetaClient._

  /** IMDb id for the first title spelling Cinemeta corroborates, or None. Pass the
   *  original/English title first — Cinemeta indexes primarily on that. */
  def findImdbId(titles: Seq[String], year: Option[Int]): Option[ImdbId] =
    titles.map(_.trimmed).filter(_.nonEmpty).distinct.iterator
      .flatMap(t => resolveTitle(t, year).iterator)
      .nextOption()

  private def resolveTitle(title: String, year: Option[Int]): Option[ImdbId] = {
    val url = searchUrl(title)
    HttpRead.json(http, url)(metasOf(url, _)).toOptionOrThrow.flatMap { metas =>
      metas.iterator.flatMap(m => candidate(m)).find(c => corroborated(c, title, year)).map(_.imdbId)
    }
  }

  private def corroborated(c: Candidate, queryTitle: String, year: Option[Int]): Boolean = {
    val q = TextNormalization.alphanumericFold(queryTitle); val n = TextNormalization.alphanumericFold(c.name)
    val exact         = q.nonEmpty && q == n
    val titleContains = TitleMatch.oneStartsWithTheOther(q, n)
    val yearMatch     = YearWindow.agrees(year, c.year, YearTolerance) == YearAgreement.Agrees
    // A year off by >1 vetoes even an EXACT title — two different films share a
    // name often enough ("Alpha" 2015 vs 2026) that a title-only resolver must not
    // bind across a year gap. When either year is unknown there's nothing to
    // contradict, so an exact title still binds.
    (exact || (titleContains && yearMatch)) && !YearWindow.contradicts(year, c.year, YearTolerance)
  }
}

object CinemetaClient {
  private val Base = "https://v3-cinemeta.strem.io/catalog/movie/top"
  private val YearTolerance = 1

  private[enrichment] final case class Candidate(imdbId: ImdbId, name: String, year: Option[Int])

  /** A catalogue entry as a candidate: it needs a `tt…` id and a name. */
  private[enrichment] def candidate(meta: CinemetaWire.Meta): Option[Candidate] =
    for {
      id   <- meta.id.map(_.trimmed).filter(_.startsWith("tt"))
      name <- meta.name.map(_.trimmed).filter(_.nonEmpty)
    } yield Candidate(ImdbId(id), name, meta.releaseInfo.flatMap(firstYear))

  /** The catalogue's `metas`: an empty array is Cinemeta's "no such film"; a document
   *  without one is not the catalogue answering. */
  private[enrichment] def metasOf(url: String, catalogue: CinemetaWire.Catalogue): ReadOutcome[Seq[CinemetaWire.Meta]] =
    catalogue.metas match {
      case Some(metas) if metas.isEmpty => ReadOutcome.none("Cinemeta: no metas")
      case Some(metas)                  => ReadOutcome.Answered(metas)
      case None                         => ReadOutcome.unexpectedBody(url, "no 'metas' array", catalogue.toString)
    }

  def searchUrl(title: String): String =
    s"$Base/search=${URLEncoder.encode(title, StandardCharsets.UTF_8)}.json"

  /** `releaseInfo` is a year ("2026") or a range ("2011-2019"); take the first year. */
  private def firstYear(releaseInfo: String): Option[Int] =
    rx"(\d{4})".findFirstIn(releaseInfo).map(_.toInt)
}
