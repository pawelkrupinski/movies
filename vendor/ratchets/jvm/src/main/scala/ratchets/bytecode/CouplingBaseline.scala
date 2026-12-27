package ratchets.bytecode

import ratchets.bytecode.Coupling.{PackageStats, Cycle, DefaultDistanceLimit, DefaultDistanceMinTypes, DefaultFanOutLimit, DefaultNewPackageCeLimit, FanOutMeasure, Graph, PackageMeasure, cycles, fans, heldFanOut, hundredths, layerViolations, moduleEdges, packages, rankViolations, splitPackages}

/** THE COUPLING BASELINE AND REPORT ([[Coupling]]'s measures written out): the rows the ratchet holds, and the
  * markdown report of the graph.
  */
object CouplingBaseline {

  /** The limits the baseline rows are cut at: a class's fan-out, a new package's Ce, a package's distance (hundredths)
    * and the types a package needs for its distance to count.
    */
  final case class Limits(
      fanOut: Int = DefaultFanOutLimit,
      newPackageCe: Int = DefaultNewPackageCeLimit,
      distance: Int = DefaultDistanceLimit,
      distanceMinTypes: Int = DefaultDistanceMinTypes)

  /** The ratchet's rows (TAB-separated `kind key value`, sorted): what bin/coupling_ratchet.py compares. A class past
    * its fan-out limit ([[heldFanOut]]) and a package of `distanceMinTypes` types or more past the distance limit get a
    * row, unless an exemption covers them.
    */
  def baselineRows(
      g: Graph,
      limits: Limits = Limits(),
      layers: Option[Layers] = None,
      exemptions: Exemptions = Exemptions.empty): Seq[String] = {
    val Limits(fanOutLimit, newPackageCeLimit, distanceLimit, distanceMinTypes) = limits
    val limitRows = Seq(
      s"limit\tfanout\t$fanOutLimit",
      s"limit\tfanout-measure\t$FanOutMeasure",
      s"limit\tnew-package-ce\t$newPackageCeLimit",
      s"limit\tdistance\t$distanceLimit",
      s"limit\tdistance-min-types\t$distanceMinTypes",
      s"limit\tdistance-measure\t$PackageMeasure"
    )
    val modules =
      moduleEdges(g, exemptions.moduleFoundations).toSeq.sorted.map { case ((a, b), n) => s"module-edge\t$a->$b\t$n" }
    val cycleEdges =
      cycles(g).flatMap(_.edges).map { case ((a, b), refs) => s"cycle-edge\t$a->$b\t${refs.size}" }.sorted
    val pkgs = packages(g, exemptions.isRoot, exemptions.ceFoundations)
    val ce = pkgs.map(p => s"ce\t${p.name}\t${p.cePackages}")
    val fanout = heldFanOut(g, exemptions).toSeq.collect {
      case (c, out) if exemptions.fanOutLimit(c, fanOutLimit).exists(out > _) => s"fanout\t$c\t$out"
    }.sorted
    val distance = pkgs.collect {
      case p
          if p.types >= distanceMinTypes && exemptions
            .distanceLimit(p.name, distanceLimit)
            .exists(hundredths(p.distance) > _) =>
        s"distance\t${p.name}\t${hundredths(p.distance)}"
    }.sorted
    val layerRows = layers.toSeq.flatMap(l => layerViolations(g, l)).map { case ((a, b), refs) =>
      s"layer-violation\t$a->$b\t${refs.size}"
    }
    val rankRows = layers.toSeq.flatMap(l => rankViolations(g, l)).map { case ((a, b), refs) =>
      s"rank-violation\t$a->$b\t${refs.size}"
    }
    limitRows ++ modules ++ cycleEdges ++ ce ++ fanout ++ distance ++ layerRows ++ rankRows
  }

  val BaselineHeader: Seq[String] = Seq(
    "# THE COUPLING BASELINE (bin/coupling-report --update writes it; bin/coupling_ratchet.py holds every push to it).",
    "# Production code only (*/src/main), from Zinc's class-dependency record and, between the classes of one source file,",
    "# their class files (the ratchets library's Coupling). One row a fact,",
    "# `kind<TAB>key<TAB>value`:",
    "#   limit        fanout: a class without a fanout row (or an exemption) has at most this fan-out; fanout-measure: how",
    "#                fan-out is counted (1: only collaborators, a data type none, with a class's uses of its own file's",
    "#                top-level classes and a file's imports charged to the classes using them); new-package-ce: a",
    "#                package without a ce row at most this Ce; distance (hundredths) and distance-min-types: a package of",
    "#                that many types or more without a distance row (or an exemption) has at most this D;",
    "#                distance-measure: how a package is counted (1: <root>.<service>.<area>, a deeper one with a",
    "#                layer-table row of its own apart from its parent; 2: the composition roots, `root` exemption rows,",
    "#                counted toward no package's types, Ca, Ce or D); logic-fanout, datafanout, databag and",
    "#                collaborator-distance: the data rules' limits, data-measure: how they are counted",
    "#   module-edge  <from>-><to>, the class references across it: a new pair is a new cross-module edge kind",
    "#   cycle-edge   <from>-><to>, a package edge inside a package cycle (a strongly connected component): FROZEN --",
    "#                the cycles the code had on 2026-11-20 may only shrink; a pair not held here fails, no trailer admits one",
    "#   ce           <package>, its efferent coupling in packages (distinct outside packages its classes use, the `ce-foundation`",
    "#                packages of quality/baselines/coupling-exemptions.tsv left out): it may not rise",
    "#   fanout       <class>, its fan-out (distinct collaborators it uses, a declared contract's members one) past the",
    "#                limit: FROZEN -- it may only fall; a new row is never admitted, only an exemption",
    "#                (quality/baselines/coupling-exemptions.tsv, with `Coupling: <why>`) lets a new class past the limit",
    "#   distance     <package>, its D in hundredths past the limit: frozen the same way",
    "#   distance-cap <package>, its frozen distance row's CEILING (hundredths): its value when frozen + 2; a split's",
    "#                +0.02 and a cycle trade's rise stop there, a fall lowers it with the row (min(ceiling, row + 2))",
    "#                and nothing raises it;",
    "#                bin/coupling_ratchet.py update writes it (not couplingReport, whose rows carry none)",
    "#   layer-violation <from>-><to>, a package edge into a higher layer (quality/baselines/coupling-layers.tsv), or",
    "#                <package>->? for a package no `layer` row places: an edge held here may stay and only go; a new one",
    "#                fails (cut it, or re-layer the table under `Coupling:`); an unplaced package always fails",
    "#   rank-violation <from>-><to>, inside an ordered layer an edge to a higher-ranked package, or <package>->? for a",
    "#                package of it with no `rank` row: held the same way",
    "#   logic-fanout, datafanout, databag <class>, collaborator-distance <package>: THE DATA RULES (the ratchets library's DataCoupling),",
    "#                frozen the same way: the fan-out counting the data types that hold logic too, the data types a",
    "#                collaborator uses, the types a data type uses, D over the collaborators alone (hundredths)",
    "# A row added or raised lands only in a commit carrying `Coupling: <why>` (the Coupling ratchet); a fall is",
    "# recorded by --update with no trailer. Module-edge weights are information: only the pair is held."
  )

  // ── the human report ──

  /** `d` to two decimal places, as the report prints D, I and A. */
  def f2(d: Double): String = { val r = math.round(d * 100); s"${r / 100}.${"%02d".format(r % 100)}" }
  private def table(header: Seq[String], rows: Seq[Seq[String]]): Seq[String] =
    Seq(header.mkString("| ", " | ", " |"), header.map(_ => "---").mkString("|", "|", "|")) ++ rows.map(
      _.mkString("| ", " | ", " |"))

  /** The markdown summary. `declared`: each module's direct Compile dependencies (build.sbt's dependsOn). */
  def report(
      g: Graph,
      declared: Map[String, Set[String]],
      top: Int = 20,
      layers: Option[Layers] = None,
      exemptions: Exemptions = Exemptions.empty): String = {
    val modules = g.types.map(_.module).distinct.sorted
    val medges = moduleEdges(g)
    val pkgs = packages(g, exemptions.isRoot, exemptions.ceFoundations)
    val fan = fans(g)
    val intro = Seq(
      "# Coupling report",
      "",
      s"Production code (`*/src/main`): ${g.types.size} top-level classes in ${pkgs.size} packages across ${modules.size} modules, " +
        s"${g.known.size} class->class dependencies (${medges.values.sum} of them across modules)."
    )
    (intro ++ modulesSection(modules, medges, declared) ++ packagesSection(pkgs) ++ cyclesSection(cycles(g)) ++
      layers.toSeq.flatMap(layersSection(g, pkgs, _)) ++ Seq("") ++
      rankedSection(g, fan, s"## Top $top classes by fan-in", top, _._1) ++
      rankedSection(g, fan, s"## Top $top classes by fan-out", top, _._2) ++
      rankedSection(
        g,
        fan,
        s"## God hubs\n\nHigh fan-in AND high fan-out: the top $top by the smaller of the two.",
        top,
        f => math.min(f._1, f._2)) ++
      limitsSection(g, pkgs, exemptions) ++ splitSection(g)).mkString("\n")
  }

  private def modulesSection(
      modules: Seq[String],
      medges: Map[(String, String), Int],
      declared: Map[String, Set[String]]): Seq[String] = {
    Seq(
      "",
      "## Modules",
      "",
      "Rows depend on columns; a cell is the class->class references across that edge.",
      ""
    ) ++ table(
      "from \\ to" +: modules,
      modules.map(a => a +: modules.map(b => if (a == b) "." else medges.get((a, b)).map(_.toString).getOrElse(""))))
      ++ Seq("", "Unexpected edges:", "") ++ unexpectedEdges(modules, medges, declared)
  }

  private def unexpectedEdges(
      modules: Seq[String],
      medges: Map[(String, String), Int],
      declared: Map[String, Set[String]]): Seq[String] = {
    val transitive = medges.keySet.toSeq.sorted.filterNot { case (a, b) => declared.getOrElse(a, Set.empty)(b) }
    val unused = declared.toSeq
      .flatMap { case (a, bs) => bs.toSeq.map(a -> _) }
      .filter { case (a, b) => modules.contains(a) && modules.contains(b) && !medges.contains((a, b)) }
      .sorted
    Seq("- none").filter(_ => transitive.isEmpty && unused.isEmpty) ++
      transitive.map { case (a, b) =>
        s"- `$a -> $b` (${medges((a, b))} refs) is used but not declared: it reaches `$b` only through another module's dependsOn"
      } ++
      unused.map { case (a, b) => s"- `$a -> $b` is declared (dependsOn) but no production class uses it" }
  }

  private def packagesSection(pkgs: Seq[PackageStats]): Seq[String] =
    Seq(
      "",
      "## Packages",
      "",
      "Ca: outside classes using the package; Ce: outside classes it uses (Ce pkgs: outside packages, what the ratchet holds); I = Ce/(Ca+Ce); A = abstract types / types; D = |A+I-1|. Sorted by D, then Ce.",
      ""
    ) ++ table(
      Seq("package", "modules", "types", "abstract", "Ca", "Ce", "Ce pkgs", "I", "A", "D"),
      pkgs
        .sortBy(p => (-math.round(p.distance * 1000), -p.ce, p.name))
        .map(p =>
          Seq(
            s"`${p.name}`",
            p.modules.mkString(" "),
            p.types.toString,
            p.abstracts.toString,
            p.ca.toString,
            p.ce.toString,
            p.cePackages.toString,
            f2(p.instability),
            f2(p.abstractness),
            f2(p.distance)
          ))
    )

  private def cyclesSection(cyc: Seq[Cycle]): Seq[String] =
    Seq("", s"## Package cycles (${cyc.size})", "") ++ (if (cyc.isEmpty) Seq("None.") else Nil) ++
      cyc.zipWithIndex.flatMap { case (c, i) =>
        s"${i + 1}. ${c.packages.map(p => s"`$p`").mkString(", ")} -- ${c.edges.size} edges inside it, lightest first (the cheapest to cut):" +:
          c.edges.map { case ((a, b), refs) =>
            s"   - `$a -> $b`: ${refs.size} refs (${sampleOf(refs)})"
          }
      }

  private def sampleOf(refs: Seq[(String, String)]): String =
    refs.take(3).map { case (x, y) => s"`$x` -> `$y`" }.mkString(", ") + (if (refs.size > 3) ", ..." else "")

  private def layersSection(g: Graph, pkgs: Seq[PackageStats], l: Layers): Seq[String] = {
    val bad = layerViolations(g, l)
    val badRank = rankViolations(g, l)
    def place(p: String): String = l.layerOf(p).map(n => l.rankOf(p).fold(s"$n")(r => s"$n.$r")).getOrElse("?")
    Seq(
      "",
      s"## Layers (${bad.size + badRank.size} violations)",
      "",
      "Each package's layer and, inside an ordered layer, its rank (quality/baselines/coupling-layers.tsv: `layer.rank`), bottom " +
        "up; a package depends only on its own layer or below, and inside an ordered layer only on its own rank or below.",
      ""
    ) ++ layerTable(pkgs, place) ++ bad.map { case ((a, b), refs) =>
      if (b == "?") s"- `$a` has no layer" else s"- `$a -> $b` points up: ${refs.size} refs (${sampleOf(refs)})"
    } ++ badRank.map { case ((a, b), refs) =>
      if (b == "?") s"- `$a` has no rank in its layer (${place(a)})"
      else
        s"- `$a -> $b` points up inside layer ${place(a).takeWhile(_ != '.')} (rank ${place(a)} -> ${place(b)}; the allowed direction is `$b -> $a`): ${refs.size} refs (${sampleOf(refs)})"
    }
  }

  private def layerTable(pkgs: Seq[PackageStats], place: String => String): Seq[String] =
    table(
      Seq("layer", "packages"),
      pkgs
        .groupBy(p => place(p.name))
        .toSeq
        .sortBy { case (n, _) =>
          // `place`'s names: "?", "<layer>" or "<layer>.<rank>", the layer and rank Ints (no dot of their own)
          val parts = n.split('.').map(x => if (x == "?") Int.MaxValue else x.toInt).toSeq.padTo(2, -1)
          (parts(0), parts(1))
        }
        .map { case (n, ps) => Seq(n, ps.map(p => s"`${p.name}`").sorted.mkString(" ")) }
    )

  private def rankedSection(
      g: Graph,
      fan: Map[String, (Int, Int)],
      title: String,
      top: Int,
      key: ((Int, Int)) => Int): Seq[String] =
    Seq(title, "") ++ table(
      Seq("class", "module", "fan-in", "fan-out"),
      fan.toSeq.sortBy { case (c, f) => (-key(f), c) }.take(top).map { case (c, (in, o)) =>
        Seq(s"`$c`", g.byName(c).module, in.toString, o.toString)
      }
    ) ++ Seq("")

  private def limitsSection(g: Graph, pkgs: Seq[PackageStats], exemptions: Exemptions): Seq[String] = {
    val held = heldFanOut(g, exemptions)
    val heldOver = held.toSeq.filter { case (c, o) => exemptions.fanOutLimit(c, DefaultFanOutLimit).exists(o > _) }
    val far = pkgs.filter(p =>
      p.types >= DefaultDistanceMinTypes && exemptions
        .distanceLimit(p.name, DefaultDistanceLimit)
        .exists(hundredths(p.distance) > _))
    Seq(
      s"## Limits: fan-out ${DefaultFanOutLimit}, distance ${f2(DefaultDistanceLimit / 100.0)}",
      "",
      "A class's held fan-out counts each declared contract it uses as one dependency; the exemptions " +
        "(quality/baselines/coupling-exemptions.tsv) take the composition roots, the registries, the typed-config root and the foundation packages out; its `ce-foundation` rows name the stable packages a package's Ce leaves out.",
      "",
      s"Classes past the fan-out limit (not exempt): ${heldOver.size} -- " +
        Seq(9, 14, 20, 30)
          .map(k =>
            s">$k: ${held.toSeq.count { case (c, o) => o > k && exemptions.fanOutLimit(c, DefaultFanOutLimit).isDefined }}")
          .mkString(", "),
      "",
      s"Packages of ${DefaultDistanceMinTypes}+ types past the distance limit (not exempt): " +
        (if (far.isEmpty) "none" else far.sortBy(-_.distance).map(p => s"`${p.name}` ${f2(p.distance)}").mkString(", ")),
      ""
    ) ++ contractLines(g, exemptions)
  }

  private def contractLines(g: Graph, exemptions: Exemptions): Seq[String] =
    exemptions.contracts.flatMap { case (name, users, members) =>
      val uses = g.known.groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }
      val using = g.types.count(t =>
        users.exists(u => Exemptions.matches(u, t.name)) && uses
          .getOrElse(t.name, Set.empty[String])
          .exists(members.contains))
      Seq(
        s"Contract `$name` (${members.size} members, one dependency for ${users.map(u => s"`$u`").mkString(" ")}; $using classes use it): " +
          members.map(m => s"`$m`").mkString(", "),
        "")
    }

  private def splitSection(g: Graph): Seq[String] = {
    val split = splitPackages(g)
    Seq("## Split packages", "") ++ (if (split.isEmpty) Seq("None.") else Nil) ++
      split.map { case (p, ms) => s"- `$p`: ${ms.map { case (m, n) => s"$m ($n)" }.mkString(", ")}" } ++ Seq("")
  }
}
