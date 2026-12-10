package services.corpus

import java.time.Clock

import models.{City, CitySlug, StoredMovieRecord}
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer

/** The census at one instant: each corpus subset, films served by (city, scope), upcoming showtimes by city, and
 *  the widest film's cinema slots. */
final case class CensusReading(corpus: Seq[(String, Int)], served: Map[(CitySlug, String), Int], showtimes: Map[CitySlug, Int], widest: Int) {
  def subset(name: String): Int = corpus.collectFirst { case (`name`, n) => n }.getOrElse(0)
}

object CensusReading {

  /** The census of `rows` against `clock`, read once (CLAUDE.md, "Read once") — what a census holding exactly these
   *  films reads. */
  def of(rows: Iterable[StoredMovieRecord], cities: Seq[City], clock: Clock, normalizer: TitleNormalizer): CensusReading = {
    val now = clock.instant()
    given LatestTitleYear = LatestTitleYear.at(now)
    val parts = rows.map(FilmCensus.of(_, normalizer, None)).toSeq
    tally(parts.iterator, CensusSubsets.counted(parts.map(_.subsets)), cities, now)
  }

  /** The census of `films`, their static subsets counted already (`static`, in [[CensusSubsets.StaticNames]]' order). */
  private[corpus] def tally(films: Iterator[FilmCensus], static: Seq[Long], cities: Seq[City], now: java.time.Instant): CensusReading = {
    val tally = CensusTally.at(cities, now)
    films.foreach(tally.add)
    CensusReading(CensusSubsets.corpus(static, tally.unresolvedScreening), tally.served.toMap, tally.upcoming.toMap, tally.widest)
  }
}
