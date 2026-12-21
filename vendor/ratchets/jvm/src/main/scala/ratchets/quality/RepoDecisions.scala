package ratchets.quality

import java.nio.file.{FileSystems, PathMatcher, Paths}

/** THE `repo-decisions` MEASURE (Paweł, 2026-12-19, option A): a method of the
  * REPOSITORY LAYER that holds [[Rules.threshold]] counted decisions or more -- a repository decides when it should
  * only read and write rows. The layer is the `repository` rows of quality/baselines/effect-rules.tsv (the same globs
  * the effect measures treat as adapters: `**` `/repo/` `**` and the trader's `dao`), so the two cannot drift. The
  * decisions are counted as `mixed` counts them (MixedMethods.counted: cyclomatic complexity less destructuring cases,
  * sequencing `for`s, two-arm matches' else arms and the SQL `&&`/`||` of a Quill quote); there is no effect site to
  * look for, a repository method is IO.
  *
  * Rows: `repo-decisions<TAB><path>:<Owner.method><TAB><decisions>`, `limit<TAB>repo-decisions<TAB>0` (every one is a
  * frozen row, as `mixed`'s), and `scanned<TAB>repository-methods<TAB><n>`, the vacuity floor: a run that found no
  * repository method looked in the wrong place.
  */
object RepoDecisions {

  /** The effect rules table's repository layer and its limit. */
  final case class Rules(repositories: Seq[String], threshold: Int) {
    private lazy val repositoryMatchers: Seq[PathMatcher] =
      repositories.map(g => FileSystems.getDefault.getPathMatcher("glob:" + g))

    def isRepository(path: String): Boolean = {
      val p = Paths.get(path)
      repositoryMatchers.exists(_.matches(p))
    }
  }

  object Rules {

    /** The rules when the table names a repository layer, none when it has no `repository` row (the measure is off). */
    def parseIfDeclared(lines: Seq[String]): Option[Rules] =
      Option.when(lines.exists(_.startsWith("repository\t")))(parse(lines))

    /** The table's `repository<TAB><glob>` and `limit<TAB>repo-decisions<TAB><n>` rows. */
    def parse(lines: Seq[String]): Rules = {
      val rows = lines.filterNot(l => l.trim.isEmpty || l.startsWith("#")).map(_.split("\t", -1).toSeq)
      val repositories = rows.collect { case r if r.headOption.contains("repository") => r(1) }
      if (repositories.isEmpty)
        throw new IllegalStateException(s"${EffectMeasures.RulesTable} names no `repository` row")
      val threshold = rows
        .collectFirst { case r if r.size >= 3 && r.headOption.contains("limit") && r(1) == "repo-decisions" => r(2).toInt }
        .getOrElse(throw new IllegalStateException(s"${EffectMeasures.RulesTable} holds no `limit repo-decisions` row"))
      Rules(repositories, threshold)
    }
  }

  /** One repository method at or past the threshold: its key, its counted decisions and what each is. */
  final case class Heavy(key: String, decisions: Int, all: Seq[MethodMeasures.Decision]) {
    def path: String = key.takeWhile(_ != ':')
  }

  /** The repository methods measured and the heavy ones among them, by key. */
  final case class Result(scanned: Int, heavy: Seq[Heavy])

  def of(measured: Map[String, Seq[QualityReport.Measured]], rules: Rules): Result = {
    val methods = measured.toSeq
      .filter { case (path, _) => rules.isRepository(path) }
      .flatMap(_._2)
    val heavy = methods.flatMap { m =>
      val decisions = MixedMethods.counted(m.method)
      if (decisions >= rules.threshold) Some(Heavy(m.key, decisions, m.method.decisions)) else None
    }
    Result(methods.size, heavy.sortBy(_.key))
  }

  /** Throws when no repository method was read: the vacuity floor, before a single row is judged. */
  def rows(result: Result): Seq[String] = {
    if (result.scanned == 0)
      throw new IllegalStateException(
        s"quality: repo-decisions scanned no repository method (the `repository` rows of ${EffectMeasures.RulesTable})")
    Seq(s"scanned\trepository-methods\t${result.scanned}", "limit\trepo-decisions\t0") ++
      result.heavy.map(h => s"repo-decisions\t${h.key}\t${h.decisions}")
  }

  /** WHY each row counts, `repo-decisions<TAB>key<TAB>decision<TAB>path:line<TAB>what` (bin/ratchet-explain). */
  def explained(result: Result): Seq[String] =
    result.heavy.flatMap(h => h.all.map(d => s"repo-decisions\t${h.key}\tdecision\t${h.path}:${d.line}\t${d.what}"))
}
