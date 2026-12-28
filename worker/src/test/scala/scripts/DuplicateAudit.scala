package scripts

import models.StoredMovieRecord
import tools.SpecClock.given


/**
 * Audit duplicate rows across alternative merge keys.
 *
 * The (title, year) documentId we ship today produces duplicates whenever cinemas
 * disagree on year reporting — `("Top Gun: Maverick", Some(2022))` and
 * `("Top Gun: Maverick", None)` are separate rows because year is part of the
 * documentId. Same film, two rows, two cards on /debug/enrichment.
 *
 * This script does NOT mutate Mongo. It reads every row and reports what
 * each merge strategy would collapse:
 *
 *   1. **By cleanTitle alone (drop year)** — most aggressive. Risks
 *      collapsing legitimate same-title-different-year films (Carrie 1976
 *      vs Carrie 2013) into one row.
 *
 *   2. **By (cleanTitle, director)** — uses cinema-reported director as the
 *      tie-breaker for sequels / remakes that share a title. Director comes
 *      from `e.director` (the merged cinema-side value).
 *
 *   3. **By imdbId** — the gold standard. Two rows that TMDB resolved to
 *      the same IMDb id are definitionally the same film. Reported for
 *      comparison; folds Polish/Cyrillic cross-script translations too.
 *
 * For each strategy, prints:
 *   - groups with >1 row
 *   - how many would collapse cleanly (consistent imdbId across the group)
 *   - how many groups have conflicting imdbId (the "SUSPECT" case — same
 *     title key, different films — strategy is unsafe)
 *   - leftover rows that no strategy could collapse
 *
 * Run: sbt "Test/runMain scripts.DuplicateAudit"
 */
object DuplicateAudit {
  def main(args: Array[String]): Unit = {
    val configuration = _root_.settings.ProcessConfiguration.resolve()
    val repository = AmbientMovieRepository.open(configuration, java.time.Clock.systemUTC())
    if !repository.enabled then { println("MONGODB_URI not set."); sys.exit(1) }

    val rows: Seq[StoredMovieRecord] = repository.findAll()
    println(s"@@ ${rows.size} rows read")
    println()

    // Helpers — the sanitized title is the same form the production documentId
    // already uses, just without the |year suffix.
    // The database's own country's rules — the ones its rows' keys were sanitized by.
    val titleNormalizer = repository.normalizer
    def titleKey(t: String): String = titleNormalizer.sanitize(t)
    def directorKey(d: Seq[String]): String =
      if d.nonEmpty then titleNormalizer.sanitize(d.mkString(", ")) else ""

    auditStrategy("Strategy 1: by sanitized title alone (drop year)", rows)(r => titleKey(r.title))
    auditStrategy("Strategy 2: by (sanitized title, normalized director)", rows) { r =>
      s"${titleKey(r.title)}|${directorKey(r.record.director)}"
    }
    auditStrategy("Strategy 3: by imdbId (only rows with imdbId)",
                  rows.filter(_.record.imdbId.isDefined))(_.record.imdbId.get.value)

    val byTitle = rows.groupBy(r => titleKey(r.title)).filter(_._2.size > 1)
    reportSafeMerges(byTitle)
    reportUnsafeCollapses(byTitle)

    repository.close()
  }

  /** Title groups of 2+ rows, split by whether their imdbIds agree (all the same, or all absent). */
  private def reportSafeMerges(byTitle: Map[String, Seq[StoredMovieRecord]]): Unit = {
    // Cross-strategy: how many rows would title-only merge collapse if we
    // ALSO required imdbId consistency (the safe subset of strategy 1)?
    println()
    println(s"════ Safe title-only merge ════")
    val safeMerges = byTitle.filter { case (_, group) => group.flatMap(_.record.imdbId).toSet.size <= 1 }
    val safeRows = safeMerges.values.map(_.size).sum
    println(s"  ${safeMerges.size} title groups would safely collapse")
    println(s"    → $safeRows rows → ${safeMerges.size} rows (saves ${safeRows - safeMerges.size})")
  }

  /** Title groups where merging is UNSAFE (different imdbIds → different films sharing a title key). */
  private def reportUnsafeCollapses(byTitle: Map[String, Seq[StoredMovieRecord]]): Unit = {
    val unsafe = byTitle.filter { case (_, group) => group.flatMap(_.record.imdbId).toSet.size > 1 }
    if unsafe.nonEmpty then {
      println()
      println(s"════ Unsafe title-only collapses (different imdbIds — would corrupt) ════")
      unsafe.toSeq.sortBy(-_._2.size).foreach { case (key, group) =>
        println(s"  key='$key'  rows=${group.size}  imdbIds=${group.flatMap(_.record.imdbId).toSet.mkString(", ")}")
        group.foreach(r =>
          println(s"    · '${r.title}' (${r.year.fold("?")(_.toString)})  imdb=${r.record.imdbId.fold("—")(_.toString)}  director=${if r.record.director.nonEmpty then r.record.director.mkString(", ") else "—"}")
        )
      }
    }
  }

  private def auditStrategy(
    label: String,
    rows:  Seq[StoredMovieRecord]
  )(key: StoredMovieRecord => String): Unit = {
    println(s"════ $label ════")
    val groups = rows.groupBy(key)
    val multi  = groups.filter(_._2.size > 1)
    val total  = multi.values.map(_.size).sum
    val rowsAfterCollapse = (rows.size - multi.values.map(_.size).sum) + multi.size

    var consistent  = 0
    var inconsistent = 0
    multi.foreach { case (_, group) =>
      val imdbIds = group.flatMap(_.record.imdbId).toSet
      if imdbIds.size <= 1 then consistent += 1 else inconsistent += 1
    }

    println(s"  total rows:                 ${rows.size}")
    println(s"  groups with >1 row:         ${multi.size}")
    println(s"  rows that would collapse:   $total → ${multi.size} (saves ${total - multi.size})")
    println(s"  rows after collapse total:  $rowsAfterCollapse")
    println(s"  groups consistent imdbId:   $consistent  (safe to merge)")
    println(s"  groups inconsistent imdbId: $inconsistent (different films — unsafe)")
    println()
  }
}
