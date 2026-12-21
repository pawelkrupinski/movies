package ratchets.bytecode

import ratchets.bytecode.Coupling.{Exemption, Exemptions, Graph, PackageStats}
import ratchets.bytecode.CouplingBaseline.Limits

/** WHAT EVERY EXEMPTION ROW IS WORTH NOW (`CouplingReport --exempted`): for each row of the coupling exemption table the
  * value its subject measures today, the limit that value is held to without the row, and a verdict. A row that exempts
  * nothing (or is gone) is STALE, and the report refuses it ([[refusals]], exit 1), so a table cannot keep rows its code
  * has outgrown. A subject the measure cannot read at all (no class in the graph) is exit 2 ([[exitCode]]).
  *
  * Every kind of [[Exemptions.AllKinds]] is answered (the spec's drift check), in two steps. First each row by its
  * kind: `class`, `registry`, `config` by the held fan-out of the classes the row names; `package`, `foundation` by
  * the distance (and collaborator distance) of the packages it names; the four data kinds by their own measured value;
  * `ce` by the package's Ce; `ce-foundation` by the Ce it takes away; `module-foundation` by the cross-module
  * references into the module; `module-pair` by the pair's edge; `root` (whose effect is no limit: it takes its classes
  * out of every package's numbers and the data rules) by the second step alone. Then THE COUNTERFACTUAL, for every kind
  * the measure reads ([[MeasuredKinds]]): the rows the first step calls stale are taken away TOGETHER, in table order,
  * and the measure re-run; a row whose removal (with the stale rows before it) adds or raises any row the measure
  * writes -- a `ce` within the new-package limit included, which the ratchet still holds -- is live, not stale. So the
  * stale rows a report refuses can all be deleted in one commit and no measured row rises (v0.33.0 judged each row
  * alone and left the `ce` rows within the limit out: see the changelog). The counterfactual only turns a stale verdict
  * live: a row past its limit that another row shadows stays live. The kinds
  * that declare a contract (`contract`, `member`, `contract-size`) are no limit exemption: [[Verdict.NotJudged]];
  * `ce` and `module-pair` rows the measure never reads keep their first-step verdict.
  */
object ExemptionStatus {

  enum Verdict {
    case Live, Stale, Gone, Unmeasured, NotJudged
  }

  /** One row's answer. `measured` and `limit` are None where the kind has no such number; `note` says why a row with
    * no measured value is stale.
    */
  final case class Status(row: Exemption, measured: Option[Int], limit: Option[Int], verdict: Verdict, note: String = "") {

    /** `kind subject measured limit verdict`, TAB-separated, an absent number empty. */
    def line: String =
      Seq(row.kind, row.pattern, measured.fold("")(_.toString), limit.fold("")(_.toString), verdict.toString.toLowerCase)
        .mkString("\t")

    /** Why the row is refused: None for a row that holds or is no limit exemption. */
    def refusal: Option[String] = (verdict, measured, limit) match {
      case (Verdict.Stale, Some(value), Some(bound)) =>
        Some(s"stale exemption: ${row.kind} ${row.pattern} measured $value <= limit $bound; delete the row")
      case (Verdict.Stale, _, _) =>
        Some(s"stale exemption: ${row.kind} ${row.pattern} exempts nothing ($note); delete the row")
      case (Verdict.Gone, _, _) =>
        Some(s"stale exemption: ${row.kind} ${row.pattern} names nothing in the code (gone: $note); delete the row")
      case (Verdict.Unmeasured, _, _) =>
        Some(s"cannot measure exemption: ${row.kind} ${row.pattern} ($note)")
      case _ => None
    }
  }

  /** What the measure read: the graph, the data rules' measure and values, the limits rows are held to. */
  final case class Measure(graph: Graph, data: DataCoupling.Measured, dataRows: Seq[DataCoupling.Row], limits: Limits = Limits())

  val NotJudgedKinds: Set[String] = Set("contract", "member", Exemptions.ContractSizeKind)

  /** The kinds the measure reads (a row of one changes what [[CouplingBaseline.baselineRows]] or the data rules write):
    * the ones the counterfactual judges.
    */
  private val MeasuredKinds: Set[String] =
    Exemptions.FanOutKinds ++ Exemptions.DistanceKinds ++ Exemptions.DataKinds + Exemptions.CeFoundationKind +
      Exemptions.ModuleFoundationKind

  val Header: Seq[String] = Seq(
    "# EXEMPTIONS MEASURED (bin/coupling-report --exempted writes it): kind, subject, measured (what the subject measures now), limit (what it is held to",
    "# without the row), verdict (live: past its limit, the row holds; stale/gone: delete the row; notjudged: a contract row, no limit)."
  )

  def statuses(measure: Measure, exemptions: Exemptions): Seq[Status] =
    if (measure.graph.types.isEmpty)
      exemptions.rows.map(r => Status(r, None, None, verdictWhenNothingRead(r), "the graph has no class: the class files were not read"))
    else {
      val context = Context(measure, exemptions)
      context.counterfactual(exemptions.rows.map(context.status))
    }

  private def verdictWhenNothingRead(row: Exemption): Verdict =
    if (NotJudgedKinds(row.kind)) Verdict.NotJudged else Verdict.Unmeasured

  /** The rows judged so far (newest first) and the stale ones among them, taken away together. */
  private final case class Judged(done: List[Status], away: List[Exemption])

  private val TakenAway = "taking the row away adds or raises no row of the measure"

  def lines(all: Seq[Status]): Seq[String] = Header ++ all.map(_.line)

  def refusals(all: Seq[Status]): Seq[String] = all.flatMap(_.refusal)

  /** 0 every row holds, 1 a row is stale or gone, 2 a row could not be measured. */
  def exitCode(all: Seq[Status]): Int =
    if (all.exists(_.verdict == Verdict.Unmeasured)) 2
    else if (all.exists(s => s.verdict == Verdict.Stale || s.verdict == Verdict.Gone)) 1
    else 0

  private final class Context(measure: Measure, exemptions: Exemptions) {
    private val graph = measure.graph
    private val limits = measure.limits
    private val classNames: Seq[String] = graph.types.map(_.name)
    private val packageNames: Set[String] = classNames.map(graph.packageOf).toSet
    private val moduleNames: Set[String] = graph.types.map(_.module).toSet
    private val held: Map[String, Int] = Coupling.heldFanOut(graph, exemptions)
    private def packagesWith(foundations: Set[String]): Seq[PackageStats] =
      Coupling.packages(graph, exemptions.isRoot, foundations & packageNames)
    private val packages: Seq[PackageStats] = packagesWith(exemptions.ceFoundations)

    def status(row: Exemption): Status =
      if (NotJudgedKinds(row.kind)) Status(row, None, None, Verdict.NotJudged)
      else if (Exemptions.DataKinds(row.kind)) data(row)
      else if (Exemptions.FanOutKinds(row.kind) || Exemptions.DistanceKinds(row.kind)) classOrPackage(row)
      else foundationOrCe(row)

    private def classOrPackage(row: Exemption): Status = row.kind match {
      case "root"                   => root(row)
      case "package" | "foundation" => distance(row)
      case _                        => fanOut(row)
    }

    private def foundationOrCe(row: Exemption): Status = row.kind match {
      case Exemptions.CeKind               => ce(row)
      case Exemptions.CeFoundationKind     => ceFoundation(row)
      case Exemptions.ModuleFoundationKind => moduleFoundation(row)
      case Exemptions.ModulePairKind       => modulePair(row)
      case other                           => throw new IllegalArgumentException(s"no exemption verdict for kind `$other`")
    }

    private def gone(row: Exemption, note: String) = Status(row, None, None, Verdict.Gone, note)

    /** Within the limit is stale, past it live. */
    private def againstLimit(row: Exemption, measured: Int, limit: Int) =
      Status(row, Some(measured), Some(limit), if (measured <= limit) Verdict.Stale else Verdict.Live)

    private def fanOut(row: Exemption): Status = {
      val named = classNames.filter(row.matches)
      if (named.isEmpty) gone(row, "no class matches")
      else againstLimit(row, named.map(held).maxOption.getOrElse(0), limits.fanOut)
    }

    /** A root counts toward no package's numbers and no data rule: no limit, so only [[counterfactual]] judges it. */
    private def root(row: Exemption): Status = {
      val named = classNames.filter(row.matches)
      if (named.isEmpty && !packageNames.exists(row.matches)) gone(row, "no class or package matches")
      else Status(row, named.map(held).maxOption, None, Verdict.Stale, TakenAway)
    }

    /** The first step's verdicts, a stale row of a [[MeasuredKinds]] kind made live when taking it away with the stale
      * rows before it adds or raises a row the measure writes.
      */
    def counterfactual(first: Seq[Status]): Seq[Status] = {
      // a gone row exempts nothing, and a gone foundation row is an error to the measure: the table is judged without them
      val present = first.filter(_.verdict != Verdict.Gone).map(_.row)
      first.foldLeft(Judged(Nil, Nil))(step(present, valuesOf(Exemptions(present)))).done.reverse
    }

    /** One row judged: a stale row of a measured kind stays stale (and joins `away`) only if the measure without it and
      * `away` raises nothing over `withAll`.
      */
    private def step(present: Seq[Exemption], withAll: Map[(String, String), String])(judged: Judged, status: Status): Judged =
      if (status.verdict != Verdict.Stale || !MeasuredKinds(status.row.kind)) judged.copy(done = status :: judged.done)
      else
        raised(withAll, valuesOf(Exemptions(present.diff(status.row :: judged.away)))) match {
          case first +: _ => judged.copy(done = live(status, first, judged.away.size) :: judged.done)
          case _          => Judged(status :: judged.done, status.row :: judged.away)
        }

    private def live(status: Status, raisedRow: String, staleBefore: Int): Status = {
      val withOthers = if (staleBefore == 0) "" else s" with the $staleBefore stale rows before it"
      status.copy(verdict = Verdict.Live, note = s"taking it away$withOthers raises $raisedRow")
    }

    /** `kind key value` of every row the measure writes under `of` (the limits aside: no exemption moves one). */
    private def valuesOf(of: Exemptions): Map[(String, String), String] =
      (CouplingBaseline.baselineRows(graph, limits, None, of) ++
        DataCoupling.baselineRows(DataCoupling.all(measure.data, of), of)).flatMap { line =>
        line.split("\\t", -1) match {
          case Array(kind, key, value) if kind != "limit" => Some((kind, key) -> value)
          case _                                          => None
        }
      }.toMap

    /** The rows of `after` that are new or higher than in `before`, sorted. */
    private def raised(before: Map[(String, String), String], after: Map[(String, String), String]): Seq[String] =
      after.toSeq.collect {
        case ((kind, key), value) if rose(before.get((kind, key)), value) =>
          s"$kind $key ${before.getOrElse((kind, key), "(new)")} -> $value"
      }.sorted

    private def rose(before: Option[String], after: String): Boolean = before match {
      case None => true
      case Some(was) =>
        (was.toIntOption, after.toIntOption) match {
          case (Some(w), Some(a)) => a > w
          case _                  => was != after
        }
    }

    private def distance(row: Exemption): Status = {
      if (!packageNames.exists(row.matches)) gone(row, "no package matches")
      else {
        val judged = packages.filter(p => row.matches(p.name) && p.types >= limits.distanceMinTypes)
        val collaborator =
          measure.dataRows.filter(r => r.kind == "collaborator-distance" && row.matches(r.key)).map(_.value)
        val measured = (judged.map(p => Coupling.hundredths(p.distance)) ++ collaborator).maxOption
        measured.fold(Status(row, None, Some(limits.distance), Verdict.Stale, s"fewer than ${limits.distanceMinTypes} types"))(
          againstLimit(row, _, limits.distance))
      }
    }

    private def data(row: Exemption): Status = {
      val packageRule = row.kind == "collaborator-distance"
      val limit = if (packageRule) DataCoupling.CollaboratorDistanceLimit else DataCoupling.classLimit(row.kind)
      val found = measure.dataRows.find(r => r.kind == row.kind && r.key == row.pattern)
      if (!(if (packageRule) packageNames(row.pattern) else graph.byName.contains(row.pattern)))
        gone(row, if (packageRule) "no such package" else "no such class")
      else found.fold(Status(row, None, Some(limit), Verdict.Stale, s"the ${row.kind} rule measures no value for it"))(f =>
        againstLimit(row, f.value, limit))
    }

    private def ce(row: Exemption): Status =
      packages.find(_.name == row.pattern).fold(gone(row, "no such package"))(p => againstLimit(row, p.cePackages, limits.newPackageCe))

    /** The packages whose Ce the row lowers: none, and the row exempts nothing. */
    private def ceFoundation(row: Exemption): Status =
      if (!packageNames(row.pattern)) gone(row, "no such package")
      else {
        val without = packagesWith(exemptions.ceFoundations - row.pattern).map(p => p.name -> p.cePackages).toMap
        val lowered = packages.count(p => without.get(p.name).exists(_ != p.cePackages))
        Status(row, Some(lowered), Some(0), if (lowered == 0) Verdict.Stale else Verdict.Live)
      }

    private def moduleFoundation(row: Exemption): Status =
      if (!moduleNames(row.pattern)) gone(row, "no such module")
      else {
        val into = graph.known.count { case (from, to) =>
          graph.byName(to).module == row.pattern && graph.byName(from).module != row.pattern
        }
        Status(row, Some(into), Some(0), if (into == 0) Verdict.Stale else Verdict.Live)
      }

    private def modulePair(row: Exemption): Status = {
      val edges = Coupling.moduleEdges(graph, exemptions.moduleFoundations & moduleNames)
      row.pattern.split("->", -1) match {
        case Array(from, to) =>
          edges.get((from, to)).fold(gone(row, "the modules have no edge"))(n => Status(row, Some(n), None, Verdict.Live))
        case _ => gone(row, "not `a->b`")
      }
    }
  }
}
