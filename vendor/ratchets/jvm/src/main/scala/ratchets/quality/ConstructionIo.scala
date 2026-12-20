package ratchets.quality

/**
 * THE SCALA `construction-io` MEASURE ("No IO at construction"; opt-in: QualityReport's `--construction`): a production type whose
 * construction -- a class's constructor, an object's static initialiser, a trait's body -- reaches IO (the clock, files, the
 * network, a database, the environment, a process, a thread pool, a warning or error logged) is a row,
 * `construction-io<TAB><path>:<Type><TAB><sites>`, its value the source lines of its body reaching IO. The sites are the
 * bytecode measure's (`EffectSites`' third output, ratchets.bytecode.MixedEffects.constructionSites, read from the class
 * files): the adapters and composition roots left out, a lazy val counted only when the body forces it.
 *
 * A type is keyed by its source name: `Foo` a class or trait, `Foo$` an object, `Outer.Inner` a nested one.
 */
object ConstructionIo {

  /** One construction site: building `typeName` (a binary name) reaches IO at `path:line`, in `method`, through `reaches`. */
  final case class Site(path: String, typeName: String, line: Int, method: String, reaches: String) {
    def key: String = s"$path:${ConstructionIo.sourceName(typeName)}"
  }

  /** The construction sites of `EffectSites`' third output (`path<TAB>type<TAB>line<TAB>method<TAB>how` a line). */
  def sites(lines: Seq[String]): Seq[Site] =
    lines.filter(_.nonEmpty).map(_.split("\t", 5)).collect {
      case Array(path, typeName, line, method, reaches) if line.nonEmpty && line.forall(_.isDigit) => Site(path, typeName, line.toInt, method, reaches)
    }

  /** A binary name's source name, its package dropped: `a.Foo` is `Foo`, `a.Foo$` (an object) `Foo$`, `a.Outer$Inner` `Outer.Inner`. */
  def sourceName(binary: String): String = {
    val simple = binary.substring(binary.lastIndexOf('.') + 1)
    val module = simple.endsWith("$")
    simple.stripSuffix("$").replace('$', '.') + (if (module) "$" else "")
  }

  /** The ratchet's rows: the limit (no type reaches IO at construction), then one row a type, its sites (source lines). */
  def rows(sites: Seq[Site]): Seq[String] =
    "limit\tconstruction-io\t0" +: counted(sites).map { case (key, n) => s"construction-io\t$key\t$n" }

  /** Each type's key and its sites (distinct source lines), by key. */
  def counted(sites: Seq[Site]): Seq[(String, Int)] =
    sites.groupBy(_.key).toSeq.map { case (key, ss) => key -> ss.map(_.line).distinct.size }.sortBy(_._1)

  /** WHY each row counts (the explain file): `construction-io<TAB>key<TAB>site<TAB>path:line<TAB>method<TAB>path to IO`. */
  def explained(sites: Seq[Site]): Seq[String] =
    sites.sortBy(s => (s.key, s.line)).map(s => s"construction-io\t${s.key}\tsite\t${s.path}:${s.line}\t${s.method}\t${s.reaches}")

  /** The report's section: how many types, how many sites, per module. */
  def report(sites: Seq[Site]): Seq[String] = {
    val byModule = counted(sites).groupBy(_._1.takeWhile(_ != '/')).toSeq.sortBy(_._1)
    Seq("", "## IO at construction", "", s"${counted(sites).size} types reach IO while built (${sites.map(s => (s.path, s.line)).distinct.size} sites):", "",
      "| module | types | sites |", "|---|---|---|") ++
      byModule.map { case (module, rows) => s"| $module | ${rows.size} | ${rows.map(_._2).sum} |" }
  }
}
