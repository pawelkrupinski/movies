package ratchets.bytecode

/** One row of the exemption table (quality/baselines/coupling-exemptions.tsv): what it names (`pattern`: a class or
  * package name, `*` any run of characters, `p.*` also `p` itself), its `kind` and `value` (`exempt` or a limit of
  * its own, or, for a contract's rows, the contract's name), whose it is and why, and the day it was added (`added`,
  * an optional sixth column: every fan-out row an agent adds carries one, bin/coupling_ratchet.py holds it).
  */
final case class Exemption(
    kind: String,
    pattern: String,
    value: String,
    owner: String,
    why: String,
    added: String = "") {
  // compiled once a row: the reports ask every row about every class, for every exemption they judge
  private val matcher: String => Boolean = Exemptions.matcher(pattern)
  def matches(name: String): Boolean = matcher(name)
}

/** THE EXEMPTIONS: the classes and packages the fan-out and distance limits do not hold (or hold to a limit of their
  * own), and the declared contracts whose members a user's fan-out counts as one.
  */
final case class Exemptions(rows: Seq[Exemption]) {
  private def limitOf(kinds: Set[String], name: String, default: Int): Option[Int] =
    rows
      .find(r => kinds(r.kind) && r.matches(name))
      .fold(Option(default))(r => if (r.value == "exempt") None else Some(r.value.toInt))

  /** A class's fan-out limit: None when exempt. */
  def fanOutLimit(cls: String, default: Int): Option[Int] = limitOf(Exemptions.FanOutKinds, cls, default)

  /** Whether `cls` is a composition root (a `root` row): counted toward no package's numbers ([[packages]]). */
  def isRoot(cls: String): Boolean = rows.exists(r => r.kind == "root" && r.matches(cls))

  /** The packages a `ce-foundation` row names: left out of every package's Ce ([[packages]]). */
  def ceFoundations: Set[String] = rows.filter(_.kind == Exemptions.CeFoundationKind).map(_.pattern).toSet

  /** The modules a `module-foundation` row names: no module-edge row points at them ([[moduleEdges]]). */
  def moduleFoundations: Set[String] = rows.filter(_.kind == Exemptions.ModuleFoundationKind).map(_.pattern).toSet

  /** The limit a data rule ([[Exemptions.DataKinds]]) holds `name` to: None when exempt, by a row of that kind or, a
    * class, by a `root` row naming it itself -- `*Wiring` would let an ordinary class named so past.
    */
  def dataLimit(rule: String, name: String, default: Int): Option[Int] =
    if (rows.exists(r => r.kind == "root" && r.pattern == name)) None else limitOf(Set(rule), name, default)

  /** A package's distance limit (hundredths): None when exempt. */
  def distanceLimit(pkg: String, default: Int): Option[Int] = limitOf(Exemptions.DistanceKinds, pkg, default)

  /** The contracts `cls` is a user of, each with its members. */
  def contractsOf(cls: String): Seq[(String, Set[String])] =
    rows
      .filter(r => r.kind == "contract" && r.matches(cls))
      .map(_.value)
      .distinct
      .sorted
      .map(name => name -> rows.filter(r => r.kind == "member" && r.value == name).map(_.pattern).toSet)

  /** Every contract: its name, its users' patterns, its members. */
  def contracts: Seq[(String, Seq[String], Seq[String])] =
    rows.filter(_.kind == "contract").map(_.value).distinct.sorted.map { name =>
      (
        name,
        rows.filter(r => r.kind == "contract" && r.value == name).map(_.pattern),
        rows.filter(r => r.kind == "member" && r.value == name).map(_.pattern).sorted)
    }
}

object Exemptions {

  /** `class`: one class past the fan-out limit by its role, an agent's exemption: its why names the role and the
    * collaborators it needs (bin/coupling_ratchet.py lints it), listed weekly for the owner to strike
    * (`bin/weekly-exceptions --since 7d`).
    */
  val FanOutKinds: Set[String] = Set("root", "registry", "config", "class")

  /** `package`: one package past the distance limit by its role, an agent's exemption, held like a `class` row: its
    * why names the role and why its D is right, listed weekly for the owner to strike.
    */
  val DistanceKinds: Set[String] = Set("root", "foundation", "package")

  /** One class or package past one of the data rules (project/DataCoupling.scala), the kind the rule's own: held like
    * a `class` row.
    */
  val DataKinds: Set[String] = Set("logic-fanout", "datafanout", "databag", "collaborator-distance")

  /** `module-pair`: a NEW module pair (`a->b`: two modules with no `module-edge` row before) admitted by name, dated
    * and reasoned (bin/coupling_check.py holds it; Paweł 2026-12-19). The measure never reads it.
    */
  val ModulePairKind: String = "module-pair"

  /** `ce-foundation`: one package (no `*`) the consumer's packages may depend on without it counting toward their Ce: a
    * stable base the dependency principle points at (a shared vocabulary, a common module). Only the `ce` rows read
    * it. A row naming no package of the code is an error ([[Coupling.packages]]).
    */
  val CeFoundationKind: String = "ce-foundation"

  /** `module-foundation`: one module (no `*`) every module may depend on without a `module-edge` row: the modules the
    * consumer's code rests on (a common module, a shared base), named like `ce-foundation` rows (Paweł 2026-12-21).
    * Only the module-edge rows read it. A row naming no module of the code is an error ([[moduleEdges]]).
    */
  val ModuleFoundationKind: String = "module-foundation"

  /** `ce`: one package (no `*`) past the new-package Ce limit by its role, its value the Ce it is held to: the row's
    * reason, for the results artifact and the page (the frozen `ce` baseline row still holds it, may only fall). The
    * measure never reads it.
    */
  val CeKind: String = "ce"

  /** The kinds naming one class or package (or pair), never a `*`. */
  val SingleKinds: Set[String] =
    DataKinds ++ Set("class", "package", ModulePairKind, CeFoundationKind, ModuleFoundationKind, CeKind)
  val ContractKinds: Set[String] = Set("contract", "member")

  /** `contract-size`: a contract declared before the member cap (bin/coupling_ratchet.py's CONTRACT_MAX_MEMBERS,
    * which holds it), grandfathered at its size -- `pattern` the contract, `value` its members at most.
    */
  val ContractSizeKind: String = "contract-size"

  val AllKinds: Set[String] =
    FanOutKinds ++ DistanceKinds ++ DataKinds ++ ContractKinds + ContractSizeKind + ModulePairKind + CeFoundationKind +
      ModuleFoundationKind + CeKind
  val empty: Exemptions = Exemptions(Nil)

  def matches(pattern: String, name: String): Boolean = matcher(pattern)(name)

  /** What `pattern` names, as a question to ask of many names: the pattern is compiled here, once. */
  private[bytecode] def matcher(pattern: String): String => Boolean = {
    val regex = java.util.regex.Pattern.compile(pattern.split("\\*", -1).map(java.util.regex.Pattern.quote).mkString(".*"))
    val itself = Option.when(pattern.endsWith(".*"))(pattern.dropRight(2))
    name => itself.contains(name) || regex.matcher(name).matches
  }

  /** The table's rows, in either of two shapes; `#` and blank lines are comments:
    *
    *   - THE ONE EXCEPTION MODEL (python/ratchets/exemptions.py, every other exception table):
    *     `kind<TAB>pattern<TAB>added<TAB>why<TAB>limit|exempt|contract`, `added` a date (YYYY-MM-DD) -- a row whose third
    *     column is a date; it names no owner (no measure reads one);
    *   - the older coupling shape, `kind<TAB>pattern<TAB>limit|exempt|contract<TAB>owner<TAB>why[<TAB>added]`, kept for
    *     the tables written in it until they are rewritten in the model's.
    *
    * An unknown kind, a value that is neither `exempt` nor a number (for an exempting kind), a member of a contract no
    * `contract` row has users for (or the reverse), or a row without its why (or, in the older shape, its owner) is an
    * error.
    */
  def parse(lines: Seq[String]): Exemptions = ExemptionTableReader.read(lines)
}
