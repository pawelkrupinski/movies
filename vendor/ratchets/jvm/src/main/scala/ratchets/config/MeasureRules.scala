package ratchets.config

/** The consumer's own names the measures need and the library cannot know (the `measure-rules.tsv` of its baselines).
  * Every row is `kind<TAB>value<TAB>why`, the why at least 20 characters; a repeated row, an unknown kind or a row of
  * another shape is an error:
  *
  *   - `root-package` the organisation's root package: every package of it is cut at the root and two segments after it,
  *     and an import from outside it is a library's;
  *   - `controller-type`, `route-interpreter`, `no-auth-route-interpreter` the route-interpreter rows of the
  *     exemption-slack tool (binary names; all three or none);
  *   - `profile` the framework profiles the repository uses (`zio`, `quill`, ...: [[Knowledge]]; a comma separated list
  *     or one row each); none enabled means the JDK's knowledge alone;
  *   - `excluded-module` a top-level module whose `src/main/scala` is not production code (a build tool, generated code);
  *   - `test-kit-module` a module whose `src/main/scala` is test support compiled as main code;
  *   - `wire-module-suffix`, `wire-path-contains`, `wire-path-suffix` where case classes are wire shapes wholesale (a module
  *     name ending, a path segment, a file name ending);
  *   - `not-entity-id` a field name ending in `Id` that is no entity's id (a process identity);
  *   - `total-get-holder` a type or constructor name whose `.get` always has a value (an own type, beside the JDK's);
  *   - `abstractness` what a package's abstractness is taken over: `types` (every type, the default) or `collaborators`
  *     (the collaborator types only, like fan-out: [[AbstractnessBase]]).
  */
/** What a package's abstractness A is taken over (the measure rules' `abstractness` row): `Types`, every type (the
  * default), or `Collaborators`, the collaborator types only, like fan-out -- a data type (a case class, an enum, an
  * object of constants) then neither dilutes A nor counts in it, and a package with no collaborator has A 0.
  */
enum AbstractnessBase {
  case Types, Collaborators
}

final case class MeasureRules(
    rootPackage: Option[String],
    controllerType: Option[String],
    routeInterpreter: Option[String],
    noAuthRouteInterpreter: Option[String],
    profiles: Seq[String] = Nil,
    excludedModules: Seq[String] = Nil,
    testKitModules: Seq[String] = Nil,
    wireModuleSuffixes: Seq[String] = Nil,
    wirePathContains: Seq[String] = Nil,
    wirePathSuffixes: Seq[String] = Nil,
    notEntityIds: Set[String] = Set.empty,
    totalGetHolders: Seq[String] = Nil,
    abstractness: AbstractnessBase = AbstractnessBase.Types) {

  /** The root package, or "" for none (no cut below the top two segments; every import is the repository's own). */
  def root: String = rootPackage.getOrElse("")

  /** The controller names (type, interpreter, no-auth interpreter) when the repository has controllers. */
  def controllers: Option[(String, String, String)] =
    for { c <- controllerType; r <- routeInterpreter; n <- noAuthRouteInterpreter } yield (c, r, n)

  /** What the measures know of the libraries this repository uses: the JDK's and its enabled profiles'. */
  lazy val knowledge: Knowledge = Knowledge.of(profiles)

  /** Whether a source's case classes are wire shapes wholesale (the `wire-*` rows). */
  def isWireSource(path: String): Boolean = {
    val module = path.takeWhile(_ != '/')
    wireModuleSuffixes.exists(module.endsWith) || wirePathContains.exists(path.contains) ||
    wirePathSuffixes.exists(path.endsWith)
  }
}

object MeasureRules {

  val Empty: MeasureRules = MeasureRules(None, None, None, None)

  private val SingleKinds =
    Set("root-package", "controller-type", "route-interpreter", "no-auth-route-interpreter", "abstractness")
  private val AbstractnessBases: Map[String, AbstractnessBase] = Map(
    "types" -> AbstractnessBase.Types,
    "collaborators" -> AbstractnessBase.Collaborators)
  private val ManyKinds = Set(
    "profile", "excluded-module", "test-kit-module", "wire-module-suffix", "wire-path-contains", "wire-path-suffix",
    "not-entity-id", "total-get-holder")
  private val Kinds = SingleKinds ++ ManyKinds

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
    def many(kind: String): Seq[String] = {
      val values = rows.filter(_._1.head == kind).flatMap(r => if (kind == "profile") r._1(1).split(",", -1).toSeq.map(_.trim) else Seq(r._1(1)))
      values.diff(values.distinct).headOption.foreach(v =>
        throw new IllegalArgumentException(s"measure-rules.tsv: `$kind` `$v` is given twice"))
      if (values.exists(_.isEmpty)) throw new IllegalArgumentException(s"measure-rules.tsv: `$kind` names an empty value")
      values
    }
    val rules = MeasureRules(
      one("root-package"),
      one("controller-type"),
      one("route-interpreter"),
      one("no-auth-route-interpreter"),
      many("profile"),
      many("excluded-module"),
      many("test-kit-module"),
      many("wire-module-suffix"),
      many("wire-path-contains"),
      many("wire-path-suffix"),
      many("not-entity-id").toSet,
      many("total-get-holder"),
      one("abstractness")
        .map(value =>
          AbstractnessBases.getOrElse(
            value,
            throw new IllegalArgumentException(
              s"measure-rules.tsv: `abstractness` is `types` or `collaborators`, not `$value`")))
        .getOrElse(AbstractnessBase.Types))
    if (Seq(rules.controllerType, rules.routeInterpreter, rules.noAuthRouteInterpreter).count(_.nonEmpty) % 3 != 0)
      throw new IllegalArgumentException(
        "measure-rules.tsv: `controller-type`, `route-interpreter` and `no-auth-route-interpreter` come together")
    rules.knowledge // an unknown profile is refused here, at the read, not at the first measure
    rules
  }
}
