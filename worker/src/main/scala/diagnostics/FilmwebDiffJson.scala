package diagnostics

import java.time.LocalDateTime

import play.api.libs.json.*
import services.cinemas.pl.FilmwebCinemaId

/**
 * Deterministic JSON rendering for [[FilmwebDiff]]: a third output alongside the
 * text report and CSV summary, with a per-film discrepancy breakdown so two days'
 * runs diff cleanly.
 *
 * Pure (no clock, no network, no I/O): [[render]] takes already-computed per-cinema
 * results + run metadata and returns a `JsValue`. Everything is SORTED — cinemas by
 * (city, cinema), discrepancies by normalised film title, screening times
 * ascending — so re-running on identical data yields byte-identical JSON. The
 * `FilmwebDiff` tool builds the [[CinemaResult]]s from the SAME normalised matching
 * it uses for the text/CSV (`FilmwebDiffTitleNormalizer`), so all three agree.
 */
object FilmwebDiffJson {

  /** Run-level metadata for `meta`. */
  final case class Meta(
    date:        String, // the run's `today`, yyyy-MM-dd
    generatedAt: String, // Instant.now() ISO-8601
    windowDays:  Option[Int], // None: no window end, everything either side publishes
    commit:      String  // GITHUB_SHA or "unknown"
  )

  /** One cinema's full comparison, rich enough to render the per-film breakdown.
   *
   *  `oursByFilm` / `fwByFilm` are normalised-title → screening times (the same
   *  maps FilmwebDiff computes for the text report). For cinemas with no Filmweb
   *  id or a failed fetch they're empty and the counts are 0; the cinema is still
   *  included so the set is stable across days. */
  final case class CinemaResult(
    city:        String,
    cinema:      String,
    filmwebId:   Option[FilmwebCinemaId],
    resolvedVia: String, // "fuzzy" | "override" | "none"
    verdict:     String,
    oursByFilm:  Map[String, Seq[LocalDateTime]],
    fwByFilm:    Map[String, Seq[LocalDateTime]]
  ) {
    def oursCount: Int = oursByFilm.valuesIterator.map(_.size).sum
    def fwCount:   Int = fwByFilm.valuesIterator.map(_.size).sum
  }

  def render(results: Seq[CinemaResult], meta: Meta): JsValue = {
    val sorted = results.sortBy(r => (r.city, r.cinema))
    Json.obj(
      "meta" -> Json.obj(
        "date"        -> meta.date,
        "generatedAt" -> meta.generatedAt,
        "windowDays"  -> meta.windowDays.fold[JsValue](JsNull)(JsNumber(_)),
        "commit"      -> meta.commit
      ),
      "summary" -> summary(sorted),
      "cinemas" -> JsArray(sorted.map(cinemaJson))
    )
  }

  private def summary(results: Seq[CinemaResult]): JsObject = {
    def count(v: String): Int = results.count(_.verdict == v)
    Json.obj(
      "cinemas"     -> results.size,
      "same"        -> count("SAME"),
      "oursExtra"   -> count("OURS_EXTRA"),
      "fwExtra"     -> count("FW_EXTRA"),
      "bothDiffer"  -> count("BOTH_DIFFER"),
      "fetchFailed" -> (count("OUR_FETCH_FAILED") + count("FW_FETCH_FAILED")),
      "noFilmwebId" -> results.count(_.verdict == "NO_FILMWEB_ID")
    )
  }

  private def cinemaJson(r: CinemaResult): JsObject = {
    val oursTimes = r.oursByFilm.valuesIterator.flatten.toSeq
    val fwTimes   = r.fwByFilm.valuesIterator.flatten.toSeq
    Json.obj(
      "city"          -> r.city,
      "cinema"        -> r.cinema,
      "filmwebId"     -> r.filmwebId.map(_.value),
      "resolvedVia"   -> r.resolvedVia,
      "ours"          -> r.oursCount,
      "fw"            -> r.fwCount,
      "shared"        -> multisetIntersect(oursTimes, fwTimes).size,
      "oursOnly"      -> multisetDiff(oursTimes, fwTimes).size,
      "fwOnly"        -> multisetDiff(fwTimes, oursTimes).size,
      "verdict"       -> r.verdict,
      "discrepancies" -> JsArray(discrepancies(r))
    )
  }

  /** Per-film breakdown — ONLY films whose ours/fw screening sets differ. Sorted
   *  by normalised film title. Exact-match films are omitted. */
  private def discrepancies(r: CinemaResult): Seq[JsObject] = {
    val films = (r.oursByFilm.keySet | r.fwByFilm.keySet).toSeq.sorted
    films.flatMap { film =>
      val ours = r.oursByFilm.getOrElse(film, Nil)
      val fw   = r.fwByFilm.getOrElse(film, Nil)
      val oursOnly = multisetDiff(ours, fw)
      val fwOnly   = multisetDiff(fw, ours)
      if oursOnly.isEmpty && fwOnly.isEmpty then None
      else Some(Json.obj(
        "film"     -> film,
        "ours"     -> ours.size,
        "fw"       -> fw.size,
        "shared"   -> multisetIntersect(ours, fw).size,
        "oursOnly" -> isoTimes(oursOnly),
        "fwOnly"   -> isoTimes(fwOnly)
      ))
    }
  }

  private val IsoMinute = java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")

  /** ISO `yyyy-MM-dd'T'HH:mm` strings, sorted ascending. */
  private def isoTimes(times: Seq[LocalDateTime]): Seq[String] =
    times.sorted.map(_.format(IsoMinute))

  // Multiset ops over LocalDateTime: count duplicates correctly. Shared with
  // FilmwebDiff's text/CSV path so all three outputs agree — a duplicate slot on
  // one side is a diff.
  private[diagnostics] def multisetIntersect(a: Seq[LocalDateTime], b: Seq[LocalDateTime]): Seq[LocalDateTime] =
    matchedAgainst(a, b)._1

  private[diagnostics] def multisetDiff(a: Seq[LocalDateTime], b: Seq[LocalDateTime]): Seq[LocalDateTime] =
    matchedAgainst(a, b)._2

  /** `a` split, in its order, into the slots `b` has a copy of left over (each copy matching once) and the rest. */
  private def matchedAgainst(a: Seq[LocalDateTime], b: Seq[LocalDateTime]): (Seq[LocalDateTime], Seq[LocalDateTime]) = {
    val left = scala.collection.mutable.HashMap.from(b.groupMapReduce(identity)(_ => 1)(_ + _))
    a.partition { x =>
      val copies = left.getOrElse(x, 0)
      if copies > 0 then left.update(x, copies - 1)
      copies > 0
    }
  }
}
