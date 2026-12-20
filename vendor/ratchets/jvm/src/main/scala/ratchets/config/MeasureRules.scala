package ratchets.config

/** The consumer's own names the measures need and the library cannot know (the `measure-rules.tsv` of its baselines):
  * `root-package<TAB><package><TAB><why>` (the organisation's root package: every package of it is cut at the root and
  * two segments after it, and an import from outside it is a library's), and the route-interpreter rows of the
  * exemption-slack tool (`controller-type`, `route-interpreter`, `no-auth-route-interpreter`: binary names; all three or
  * none). A row without a why, a repeated row or a row of another kind is an error.
  */
final case class MeasureRules(
    rootPackage: Option[String],
    controllerType: Option[String],
    routeInterpreter: Option[String],
    noAuthRouteInterpreter: Option[String]) {

  /** The root package, or "" for none (no cut below the top two segments; every import is the repository's own). */
  def root: String = rootPackage.getOrElse("")

  /** The controller names (type, interpreter, no-auth interpreter) when the repository has controllers. */
  def controllers: Option[(String, String, String)] =
    for { c <- controllerType; r <- routeInterpreter; n <- noAuthRouteInterpreter } yield (c, r, n)
}

object MeasureRules {

  val Empty: MeasureRules = MeasureRules(None, None, None, None)

  private val Kinds = Set("root-package", "controller-type", "route-interpreter", "no-auth-route-interpreter")

  def parse(lines: Seq[String]): MeasureRules = {
    val rows = lines.zipWithIndex.filterNot { case (l, _) => l.trim.isEmpty || l.startsWith("#") }.map { case (l, i) =>
      (l.split("\t", -1).toSeq, i + 1)
    }
    rows.foreach { case (row, n) =>
      if (!Kinds(row.head)) throw new IllegalArgumentException(s"measure-rules.tsv line $n: unknown row kind `${row.head}`")
      if (row.size != 3 || row(1).trim.isEmpty || row(2).trim.length < 20)
        throw new IllegalArgumentException(s"measure-rules.tsv line $n: expected `${row.head}<TAB>value<TAB>why`, the why at least 20 characters")
    }
    def one(kind: String): Option[String] = rows.filter(_._1.head == kind).map(_._1(1)) match {
      case Seq()      => None
      case Seq(value) => Some(value)
      case _          => throw new IllegalArgumentException(s"measure-rules.tsv: `$kind` is given twice")
    }
    val rules = MeasureRules(
      one("root-package"),
      one("controller-type"),
      one("route-interpreter"),
      one("no-auth-route-interpreter"))
    if (Seq(rules.controllerType, rules.routeInterpreter, rules.noAuthRouteInterpreter).count(_.nonEmpty) % 3 != 0)
      throw new IllegalArgumentException(
        "measure-rules.tsv: `controller-type`, `route-interpreter` and `no-auth-route-interpreter` come together")
    rules
  }
}
