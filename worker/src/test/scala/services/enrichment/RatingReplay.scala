package services.enrichment

import models.{CacheKey, MovieRecord}
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.movies.{CaffeineMovieCache, InMemoryMovieRepository}
import services.tasks.BulkRefreshResult

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters._
import scala.util.Try

/**
 * What the rating sources' golden replays share ([[RatingSitesReplaySpec]], [[ImdbSourcesReplaySpec]]): the scenario's
 * rows put in a cache over an in-memory repository, the cadence reports and answers written as text, a walk's summary
 * and rows, and the checked-in text compared.
 */
private[enrichment] object RatingReplay {

  /** A row as the scenario names it: its title, year and record. */
  final case class Row(title: String, year: Option[Int], record: MovieRecord)

  type Cadence = (CacheKey, Option[Int], Option[String]) => Unit

  /** `rows` in a cache over an in-memory repository whose seeding writes are forgotten: the replay counts its own. */
  def cacheOf(rows: Seq[Row]): (CaffeineMovieCache, InMemoryMovieRepository) = {
    val repository = new InMemoryMovieRepository(rows.map(r => (r.title, r.year, r.record)), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    (cache, repository)
  }

  /** A cadence recorder writing each report into `sink` as `title|tmdbId|badge`. */
  def cadenceInto(sink: ConcurrentLinkedQueue[String]): Cadence =
    (k, id, v) => { sink.add(s"${k.cleanTitle}|${id.getOrElse("-")}|${v.getOrElse("-")}"); () }

  /** The per-row line's cadence suffix: empty when nothing was reported. */
  def cadenceSuffix(sink: ConcurrentLinkedQueue[String]): String =
    if (sink.isEmpty) "" else s"; cadence=${sink.asScala.toSeq.sorted.mkString(",")}"

  /** A walk's cadence reports, one line each. */
  def cadenceLines(sink: ConcurrentLinkedQueue[String]): Seq[String] = sink.asScala.toSeq.sorted.map(c => s"  cadence $c")

  /** What a per-row refresh answered, or which exception it threw. */
  def answer(run: => Option[String]): String =
    Try(run).fold(e => s"threw ${e.getClass.getSimpleName}", v => s"answered ${v.getOrElse("-")}")

  /** The rows keyed as the per-row refresh keys them, as an operator's re-check is handed them. */
  def keyed(cache: CaffeineMovieCache, rows: Seq[Row]): Seq[(CacheKey, MovieRecord)] =
    rows.flatMap(row => { val key = cache.keyOf(row.title, row.year); cache.get(key).map(key -> _) })

  /** A walk's summary, its timing folded out. */
  def summaryOf(summary: BulkRefreshResult): String =
    s"walked=${summary.walked} changed=${summary.changed} discovered=${summary.discovered} failed=${summary.failed} " +
      s"message=${summary.message.replaceAll("""\d+ms""", "Nms")}"

  /** What each of `rows` holds after a walk, by `owned`, one line each. */
  def rowLines(cache: CaffeineMovieCache, rows: Seq[Row], owned: MovieRecord => String): Seq[String] =
    rows.map(row => s"  ${row.title} (${row.year.getOrElse("-")}): " + cache.get(cache.keyOf(row.title, row.year)).fold("gone")(owned))

  /** The checked-in text at `goldenPath`; when `actual` differs, `actual` is written to `actualPath` for a diff. */
  def golden(goldenPath: String, actualPath: String, actual: String): String = {
    val golden = Try(new String(Files.readAllBytes(Paths.get(goldenPath)), StandardCharsets.UTF_8)).getOrElse("")
    if (actual != golden) {
      val out = Paths.get(actualPath)
      Files.createDirectories(out.getParent)
      Files.write(out, actual.getBytes(StandardCharsets.UTF_8))
    }
    golden
  }
}
