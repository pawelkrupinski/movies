package ratchets.bytecode

import ratchets.bytecode.Coupling.{Exemptions, Graph}

/** THE DATA SIDE OF COUPLING, beside the rules of project/Coupling.scala and never instead of them: what those rules
  * leave uncounted because it is DATA. Ported from the earlier standalone coupling measure 5 (2026-12-10) over the
  * classification and package cut; each rule is a row kind of its own in quality/baselines/coupling-baseline.tsv, so a
  * class's `fanout` and a package's `distance` are measured and held exactly as before:
  *
  *   - `logic-fanout`: a class's collaborators as `fanout` counts them, plus every data type holding more LOGIC than a
  *     data type may ([[MethodCut]], [[DecisionCut]]): logic moved into a case class or an object of pure functions
  *     stays in the count;
  *   - `datafanout`: the data types a collaborator class uses;
  *   - `databag`: the other types a data type uses, a shape holding a domain's worth of shapes;
  *   - `collaborator-distance`: a package's distance from the main sequence with its abstractness taken over its
  *     collaborators alone, so its case classes do not dilute it.
  *
  * Only what somebody WROTE counts, so a macro or a moved package never moves a row (project/WrittenCode.scala): a
  * type's logic is what its source gives it, and `datafanout` and `databag` count a type the class's source NAMES --
  * not one a schema derivation reaches or a type inference passes through. An id counts as the primitive it wraps
  * (`ClientId(value: UUID) extends AnyVal`, an opaque alias), so typing an id never makes a class look worse.
  *
  * Compiled twice, as Coupling.scala is.
  */
object DataCoupling {

  /** The deciding methods and the decisions a DATA type may hold; more of either makes it count as a collaborator.
    * The earlier tool's cut: the 95th percentile of its data types (2026-11-26), three quarters of which hold none.
    */
  val MethodCut: Int = 4
  val DecisionCut: Int = 9

  val LogicFanOutLimit: Int = 9
  val DataFanOutLimit: Int = 15
  val DataBagLimit: Int = 9

  private val ClassLimits: Map[String, Int] =
    Map("logic-fanout" -> LogicFanOutLimit, "datafanout" -> DataFanOutLimit, "databag" -> DataBagLimit)

  /** The limit a class kind (`logic-fanout`, `datafanout`, `databag`) holds without an exemption. */
  def classLimit(kind: String): Int = ClassLimits(kind)

  /** Hundredths, over the packages the `distance` rule judges ([[Coupling.DefaultDistanceMinTypes]]). */
  val CollaboratorDistanceLimit: Int = 20

  /** How the four kinds are measured, a limit row: raise it with any change to what counts, which re-takes the rows. 2:
    * the `X$package` a top-level opaque alias compiles into counts as the alias does, not at all.
    */
  val DataMeasure: Int = 2

  /** One source file as the data rules read it: its top-level types, the names it writes, the types of it that only
    * wrap a value, and the logic it wrote into each of its named types.
    */
  final case class SourceShape(
      tops: Set[String],
      names: Set[String],
      values: Set[String],
      logic: Map[String, WrittenCode.Logic])

  /** What the data rules measure. `graph`: the production graph with the data types of too much logic judged
    * collaborators; `collaborators`: the top-level types any named type of which is a collaborator; `uses`: the edges
    * the using class's source names, less the ones into a wrapped value.
    */
  final case class Measured(graph: Graph, collaborators: Set[String], uses: Set[(String, String)])

  /** `graph` (the repository's own, unchanged) measured again: `coupledBy` gives the edges into a collaborator under a verdict
    * ([[Coupling.Collaborators.coupledEdges]]), `topOf` a named type's top-level type.
    */
  def measure(
      graph: Graph,
      sources: Seq[SourceShape],
      coupledBy: (String => Boolean) => Set[(String, String)],
      topOf: String => String,
      infrastructure: Set[String] = Set.empty): Measured = {
    val logic = sources.flatMap(_.logic).toMap
    val reasons = withLogic(graph.collaboratorWhy, logic, infrastructure)
    val namesIn = sources.flatMap(s => s.tops.map(_ -> s.names)).toMap
    val values = sources.flatMap(_.values).toSet
    // a package object's and a file's top-level definitions are named by their own names, not their holder's
    def named(from: String, to: String): Boolean =
      to.endsWith("$package") || to
        .endsWith(".package") || namesIn.get(from).exists(_(to.substring(to.lastIndexOf('.') + 1)))
    Measured(
      graph.copy(
        data = graph.data -- reasons.keySet,
        collaboratorWhy = reasons,
        coupledEdges = Some(coupledBy(reasons.contains))),
      reasons.keySet.map(topOf),
      graph.known.filter { case (from, to) => !values(to) && named(from, to) }
    )
  }

  private val WithLogic = "data type with logic"

  /** `reasons` with every data type of too much logic. The reason is the type's own and does not spread: a type holding
    * such a type stays data. An infrastructure type ([[Coupling.Collaborators.infrastructureType]]) is judged by no rule.
    */
  def withLogic(
      reasons: Map[String, String],
      logic: Map[String, WrittenCode.Logic],
      infrastructure: Set[String] = Set.empty): Map[String, String] =
    reasons ++ logic.collect {
      case (unit, l)
          if !reasons.contains(unit) && !Coupling.Collaborators.infrastructureType(infrastructure)(unit) &&
            (l.methods > MethodCut || l.decisions > DecisionCut) =>
        unit -> s"$WithLogic: ${l.methods} deciding methods, ${l.decisions} decisions"
    }

  /** One thing measured: its row kind, its class or package, its value, and what makes the value. */
  final case class Row(kind: String, key: String, value: Int, behind: String)

  /** Every class's and package's value of each kind, under its limit or past it. */
  def all(m: Measured, exemptions: Exemptions): Seq[Row] = {
    val targets = m.uses.diff(m.graph.coupled).groupBy(_._1).map { case (from, es) => from -> es.map(_._2) }
    val references = m.uses.groupBy(_._1).map { case (from, es) => from -> es.map(_._2) }
    def row(kind: String, cls: String, of: Set[String]) = Row(kind, cls, of.size, of.toSeq.sorted.mkString(","))
    val (collaborators, data) = m.graph.types.map(_.name).partition(m.collaborators)
    Coupling.heldTargets(m.graph, exemptions).toSeq.map { case (c, ts) => row("logic-fanout", c, ts) } ++
      collaborators.map(c => row("datafanout", c, targets.getOrElse(c, Set.empty))) ++
      data.map(t => row("databag", t, references.getOrElse(t, Set.empty))) ++
      distances(m, exemptions)
  }

  /** Each package's distance with abstractness over its collaborators. A package without one has no abstractness to
    * take: 0, as an empty package's.
    */
  private def distances(m: Measured, exemptions: Exemptions): Seq[Row] = {
    val judged = m.graph.types
      .filter(t => m.collaborators(t.name) && !exemptions.isRoot(t.name))
      .groupBy(t => m.graph.packageOf(t.name))
    Coupling.packages(m.graph, exemptions.isRoot).filter(_.types >= Coupling.DefaultDistanceMinTypes).map { p =>
      val ts = judged.getOrElse(p.name, Nil)
      val abstracts = ts.count(_.isAbstract)
      val abstractness = if (ts.isEmpty) 0.0 else abstracts.toDouble / ts.size
      Row(
        "collaborator-distance",
        p.name,
        Coupling.hundredths(math.abs(abstractness + p.instability - 1)),
        s"A ${CouplingBaseline.f2(abstractness)} ($abstracts abstract of ${ts.size} collaborators, ${p.types} types), " +
          s"I ${CouplingBaseline.f2(p.instability)} (Ce ${p.ce}, Ca ${p.ca})"
      )
    }
  }

  private def limitOf(row: Row, exemptions: Exemptions): Option[Int] = row.kind match {
    case "collaborator-distance" =>
      exemptions
        .dataLimit(row.kind, row.key, CollaboratorDistanceLimit)
        .filter(_ => exemptions.distanceLimit(row.key, CollaboratorDistanceLimit).nonEmpty)
    case kind => exemptions.dataLimit(kind, row.key, ClassLimits(kind))
  }

  /** The ratchet's rows: the limits, then everything past its limit that no exemption covers. A composition root is
    * exempt by its own name only ([[Exemptions.dataLimit]]); a package also by the row exempting its `distance`.
    */
  def baselineRows(rows: Seq[Row], exemptions: Exemptions): Seq[String] =
    Seq(
      s"limit\tlogic-fanout\t$LogicFanOutLimit",
      s"limit\tdatafanout\t$DataFanOutLimit",
      s"limit\tdatabag\t$DataBagLimit",
      s"limit\tcollaborator-distance\t$CollaboratorDistanceLimit",
      s"limit\tdata-measure\t$DataMeasure"
    ) ++ rows
      .filter(r => limitOf(r, exemptions).exists(r.value > _))
      .map(r => s"${r.kind}\t${r.key}\t${r.value}")
      .sorted

  /** The evidence behind every value (bin/coupling-report --out keeps it as shapes.tsv): `kind key value behind` a
    * line, and each data type that counts as a collaborator for its logic as `logic <type> <why>`.
    */
  def evidenceRows(m: Measured, rows: Seq[Row]): Seq[String] =
    rows.map(r => s"${r.kind}\t${r.key}\t${r.value}\t${r.behind}").sorted ++
      m.graph.collaboratorWhy.toSeq.sorted.collect {
        case (unit, why) if why.startsWith(WithLogic) => s"logic\t$unit\t$why"
      }
}
