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
  *     (the collaborator types only, like fan-out: [[AbstractnessBase]]);
  *   - `id-name` an exact parameter or field name that is an entity's id though it does not end in `Id` or `Ids`
  *     (a slug naming a city or a venue): the string-id measure counts a bare type on it;
  *   - `test-tree` a source tree under every top-level module, beside `src/test/scala`, that holds test code
  *     (`src/it/scala`): the test clone, test length and test family measures read it;
  *   - `test-method-lines` the line limit of a test method (a number, 1 or more): off unless given, then the
  *     `test-method-lines` rows list every test method past it, as `method-lines` does the production ones;
  *   - `parameters-rule` what exempts a class constructor from the `parameters` count: `dependencies` (the default: its
  *     parameters carry no data by their syntax) or `collaborators` (every parameter is a collaborator by the
  *     `--collaborators` table's verdicts: [[ParametersRule]]);
  *   - `opt-in` a per-source kind that is off unless asked for: `hand-release`, `implicit-use`, `mutable-sink`, `pass-through`, `object-state`,
  *     `mutable-signature` ([[OptInKind]]);
  *   - `implicit-allowed` a type, by its last name, that a library of the repository demands as an implicit parameter:
  *     `implicit-use` does not count it, beside the language's and the common libraries' own (`ImplicitUses.Allowed`);
  *   - `mutable-allowed` a mutable type, by its last name, that a library of the repository demands in a signature (a
  *     driver's document, a scheduler's job data): `mutable-signature` does not count it.
  */
/** A per-source kind a repository asks for (the measure rules' `opt-in` rows): off unless a row names it, so a
  * consumer that did not ask sees no row of it after a bump.
  */
enum OptInKind derives CanEqual {
  case HandRelease
  case ImplicitUse
  case MutableSink
  case PassThrough
  case ObjectState
  case MutableSignature
}

/** What a package's abstractness A is taken over (the measure rules' `abstractness` row): `Types`, every type (the
  * default), or `Collaborators`, the collaborator types only, like fan-out -- a data type (a case class, an enum, an
  * object of constants) then neither dilutes A nor counts in it, and a package with no collaborator has A 0.
  */
enum AbstractnessBase derives CanEqual {
  case Types, Collaborators
}

/** What exempts a class constructor from the `parameters` count (the measure rules' `parameters-rule` row):
  * `Dependencies` (the default), no parameter carries data by its syntax (a default value, a scalar, an id, a tuple); or
  * `Collaborators`, every parameter is a collaborator, a type that is no standard value, no data type the
  * `--collaborators` table records and no opaque alias of one, nor a container of such.
  */
enum ParametersRule derives CanEqual {
  case Dependencies, Collaborators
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
    notEntityIdNames: Set[String] = Set.empty,
    totalGetHolders: Seq[String] = Nil,
    abstractness: AbstractnessBase = AbstractnessBase.Types,
    idNames: Set[String] = Set.empty,
    testTrees: Seq[String] = Nil,
    testMethodLines: Option[Int] = None,
    parametersRule: ParametersRule = ParametersRule.Dependencies,
    optIns: Set[OptInKind] = Set.empty,
    implicitAllowed: Set[String] = Set.empty,
    mutableAllowed: Set[String] = Set.empty) {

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
    Set(
      "root-package", "controller-type", "route-interpreter", "no-auth-route-interpreter", "abstractness",
      "test-method-lines", "parameters-rule")
  private val AbstractnessBases: Map[String, AbstractnessBase] = Map(
    "types" -> AbstractnessBase.Types,
    "collaborators" -> AbstractnessBase.Collaborators)
  private val ParametersRules: Map[String, ParametersRule] = Map(
    "dependencies" -> ParametersRule.Dependencies,
    "collaborators" -> ParametersRule.Collaborators)
  private val OptIns: Map[String, OptInKind] =
    Map("hand-release" -> OptInKind.HandRelease, "implicit-use" -> OptInKind.ImplicitUse, "mutable-sink" -> OptInKind.MutableSink,
      "pass-through" -> OptInKind.PassThrough,
      "object-state" -> OptInKind.ObjectState,
      "mutable-signature" -> OptInKind.MutableSignature)
  private val ManyKinds = Set(
    "opt-in", "implicit-allowed", "mutable-allowed",
    "profile", "excluded-module", "test-kit-module", "wire-module-suffix", "wire-path-contains", "wire-path-suffix",
    "not-entity-id", "total-get-holder", "id-name", "test-tree")
  private val Kinds = SingleKinds ++ ManyKinds

  def parse(lines: Seq[String]): MeasureRules = {
    val rows = TsvRows.numbered(lines)
    rows.foreach { case (row, n) => checkShape(row, n) }
    def one(kind: String): Option[String] = rows.filter(_._1.headOption.contains(kind)).map(_._1(1)) match {
      case Seq()      => None
      case Seq(value) => Some(value)
      case _          => throw new IllegalArgumentException(s"measure-rules.tsv: `$kind` is given twice")
    }
    def many(kind: String): Seq[String] = {
      val values = rows.filter(_._1.headOption.contains(kind)).flatMap(r => if (kind == "profile") r._1(1).split(",", -1).toSeq.map(_.trim) else Seq(r._1(1)))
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
      one("abstractness").map(abstractnessOf).getOrElse(AbstractnessBase.Types),
      many("id-name").toSet,
      many("test-tree"),
      one("test-method-lines").map(testMethodLinesOf),
      one("parameters-rule").map(parametersRuleOf).getOrElse(ParametersRule.Dependencies),
      many("opt-in").map(optInOf).toSet,
      many("implicit-allowed").map(typeNameOf("implicit-allowed", _)).toSet,
      many("mutable-allowed").map(typeNameOf("mutable-allowed", _)).toSet)
    if (Seq(rules.controllerType, rules.routeInterpreter, rules.noAuthRouteInterpreter).count(_.nonEmpty) % 3 != 0)
      throw new IllegalArgumentException(
        "measure-rules.tsv: `controller-type`, `route-interpreter` and `no-auth-route-interpreter` come together")
    val _ = rules.knowledge // an unknown profile is refused here, at the read, not at the first measure
    rules
  }

  /** One row's kind and width: a known kind, `kind<TAB>value<TAB>why` with the why at least 20 characters. */
  private def checkShape(row: Seq[String], number: Int): Unit = {
    if (!row.headOption.exists(Kinds)) throw new IllegalArgumentException(s"measure-rules.tsv line $number: unknown row kind `${row(0)}`")
    if (row.size != 3 || row(1).trim.isEmpty || row(2).trim.length < 20)
      throw new IllegalArgumentException(s"measure-rules.tsv line $number: expected `${row(0)}<TAB>value<TAB>why`, the why at least 20 characters")
  }

  private def abstractnessOf(value: String): AbstractnessBase =
    AbstractnessBases.getOrElse(
      value,
      throw new IllegalArgumentException(s"measure-rules.tsv: `abstractness` is `types` or `collaborators`, not `$value`"))

  private def parametersRuleOf(value: String): ParametersRule =
    ParametersRules.getOrElse(
      value,
      throw new IllegalArgumentException(
        s"measure-rules.tsv: `parameters-rule` is `dependencies` or `collaborators`, not `$value`"))

  private def optInOf(value: String): OptInKind =
    OptIns.getOrElse(
      value,
      throw new IllegalArgumentException(
        s"measure-rules.tsv: `opt-in` names ${OptIns.keys.toSeq.sorted.map(k => s"`$k`").mkString(" or ")}, not `$value`"))

  /** A type's name as the measure matches it: no qualifier and no type arguments, which would never match. */
  private def typeNameOf(kind: String, value: String): String =
    if (!value.exists(character => character == '.' || character == '[')) value
    else throw new IllegalArgumentException(
      s"measure-rules.tsv: `$kind` takes a type's last name, without qualifier or type arguments, not `$value`")

  private def testMethodLinesOf(value: String): Int =
    value.toIntOption.filter(_ >= 1).getOrElse(
      throw new IllegalArgumentException(s"measure-rules.tsv: `test-method-lines` is a line limit, 1 or more, not `$value`"))
}
