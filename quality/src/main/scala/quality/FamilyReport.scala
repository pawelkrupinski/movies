package quality

import quality.Families.{Family, Health, Limits, TypeDef}

/**
 * The words behind a family's score (quality.Families): the ranked table `scripts/family-report` prints and the lines
 * `scripts/ratchet-explain family <root>` reads. Every family names its DOMINANT component -- the one giving the most smell
 * points --, why (the shapes behind it) and its top contributing members, so a reader sees at once whether a high score is a
 * real smell or a measure's artefact (the owner, 2026-12-14: "do you distinguish between healthy family hierarchies and unhealthy
 * ones?").
 */
object FamilyReport {

  /** The members shown as a family's top contributors. */
  val Contributors = 3

  /** A component's name as a reader says it (`family-concepts` is "concepts"). */
  def said(kind: String): String = kind.stripPrefix("family-")

  /** Each member's smell points -- 2 for every clone group, concept or bypass it is in, 1 for each method past a limit, 3 for
   *  every shape it copies as a fake --, the highest first, members with none left out. */
  def contributors(h: Health): Seq[(TypeDef, Int)] = {
    val shares = h.clones.flatMap(_.members.map(_ -> 2)) ++ h.concepts.flatMap(_.members.map(_ -> 2)) ++ h.bypassing.map(_ -> 2) ++
      h.overLimit.map { case (m, _) => m -> 1 } ++ h.drifting.flatMap(_.fakes.map(_ -> 3))
    shares.groupMapReduce(_._1)(_._2)(_ + _).toSeq.sortBy { case (m, points) => (-points, m.path, m.startLine) }
  }

  /** Why the dominant component scores: the shapes behind it, briefly. */
  def why(h: Health): String = h.dominant.fold("no smell") {
    case "family-clones" =>
      val largest = h.clones.sortBy(c => (-c.members.size, -c.tokens)).take(2).map(c => s"${c.tokens} tokens x${c.members.size}")
      s"${h.cloneCount} clones holding logic among ${h.judged} judged members (${largest.mkString(", ")})"
    case "family-concepts" =>
      val names = h.concepts.sortBy(c => (-c.members.size, c.name)).take(4).map(c => s"${c.name} x${c.members.size}")
      s"${h.conceptCount} helpers repeated across members (${names.mkString(", ")})"
    case "family-bypass" =>
      s"${h.bypassing.size} of ${h.wrapping.size} wrapping members bypass ${h.forwardingBases.map(_.name).mkString(" / ")} (${h.bypassing.take(2).map(label).mkString(", ")})"
    case "family-over-limit" =>
      s"${h.overLimit.size} methods past a limit (${h.overLimit.take(2).map { case (m, o) => s"${label(m)}.${o.name} ${o.what}" }.mkString(", ")})"
    case _ =>
      s"${h.drift} shapes a fake re-implements (${h.drifting.take(2).map(d => s"${d.shape} in ${d.fakes.map(label).mkString("/")}").mkString(", ")})"
  }

  /** The family measured under each of its bases holding `minimum` members or more -- the findings whose members lie within
   *  the base's subtree, at the same density -- the largest first: which branch of a big family the smell sits in. */
  def breakdown(h: Health, minimum: Int): Seq[Health] =
    h.family.bases.map { base =>
      val below = Families.descendantsWithin(base, h.family).filterNot(_ == base)
      val inside = below.toSet
      def within(members: Seq[TypeDef]): Boolean = members.count(inside) > 1
      val family = Family(base, below.filter(_.shape.isAbstract), below.filterNot(_.shape.isAbstract), h.family.contract)
      Health(family, h.clones.filter(c => within(c.members)), h.concepts.filter(c => within(c.members)), h.bypassing.filter(inside),
        h.forwardingBases, h.overLimit.filter { case (m, _) => inside(m) }, h.drifting.filter(d => (d.fakes ++ d.production).exists(inside)),
        h.wrapping.filter(inside))
    }.filter(_.members >= minimum).sortBy(b => (-b.members, b.family.root.id))

  /** A member as a reader names it: its simple name, an anonymous one by its parents. */
  def label(t: TypeDef): String = if (t.name.isEmpty) s"new ${t.parents.mkString(" with ")}@${t.path.split('/').last}:${t.startLine}" else t.name

  /** One line for each family past the score limit, naming its rows and what to fix first: the dominant component, why, and
   *  the members giving the most points with where they are (printed by the measure, so a refused push says what to fix). */
  def pastLines(healths: Seq[Health], limits: Limits): Seq[String] =
    Families.past(healths, limits).map { h =>
      val rows = (s"family ${h.score}" +: h.components.filter(_._2 > 0).map { case (k, v) => s"$k $v" }).mkString(", ")
      s"family ${h.family.root.id} past ${limits.score} (rows: $rows): ${h.dominant.fold("no smell")(d => s"${said(d)}: ${why(h)}")}; " +
        s"fix first: ${contributors(h).take(Contributors).map { case (m, p) => s"${label(m)} ${m.where} ($p)" }.mkString(", ")}"
    }

  /** The top families with their components (`scripts/family-report`). */
  def report(healths: Seq[Health], limits: Limits, shown: Int = 10): Seq[String] = {
    val all = Families.ranked(healths, limits)
    Seq("", "## Families of implementations", "",
      s"${all.size} families of ${limits.minimum}+ members (${limits.minimumCloned}+ when two share a clone); ${Families.past(healths, limits).size} past the score limit ${limits.score}.",
      "Smell = 3 x drift + 2 x (clones + concepts) + over-limit, each a count of DISTINCT shapes holding logic;",
      "score = round(100 x smell / max(judged, 10) + 20 x bypassing / wrapping), judged = the members less the scenario-data stubs.", "",
      "| family | score | smell | members (judged/prod/scenario) | clones | concepts | bypass | over-limit | drift | dominant | why | top members |",
      "|---|---|---|---|---|---|---|---|---|---|---|---|") ++
      all.take(shown).map { h =>
        s"| `${h.family.root.id}` | ${h.score} | ${h.smell} | ${h.members} (${h.judged}/${h.production}/${h.scenario}) | ${h.cloneCount} | ${h.conceptCount} | " +
          s"${h.bypassing.size} | ${h.overLimit.size} | ${h.drift} | ${h.dominant.fold("-")(said)} | ${why(h)} | " +
          s"${contributors(h).take(Contributors).map { case (m, p) => s"${label(m)} $p" }.mkString(", ")} |"
      }
  }

  /** One `family<TAB><root><TAB><what><TAB><where><TAB><detail>` line for each finding behind a measured family's row
   *  (scripts/ratchet-explain family <root>): its score, dominant component and top contributors first. */
  def explained(healths: Seq[Health], limits: Limits): Seq[String] =
    Families.ranked(healths, limits).flatMap { h =>
      val key = h.family.root.id
      def line(what: String, where: String, detail: String) = s"family\t$key\t$what\t$where\t$detail"
      def kind(t: TypeDef) = if (t.production) "production" else if (t.scenario) "test, scenario data" else "test"
      Seq(line("score", h.family.root.where, s"${h.score}: smell ${h.smell} over ${h.judged} judged of ${h.members} members (${h.production} production, " +
        s"${h.scenario} scenario-data stubs), bypass ${h.bypassing.size} of ${h.wrapping.size} wrappers; " +
        h.contributions.map { case (k, c) => f"${said(k)} $c%.0f" }.mkString(", ")),
        line("dominant", h.family.root.where, s"${h.dominant.fold("none")(said)}: ${why(h)}")) ++
        contributors(h).take(Contributors).map { case (m, p) => line("contributor", m.where, s"${label(m)} (${kind(m)}): $p points") } ++
        breakdown(h, limits.minimum).map(b => line("branch", b.family.root.where, s"${b.family.root.name}: score ${b.score}, smell ${b.smell} over " +
          s"${b.judged} judged of ${b.members} members; ${b.dominant.fold("no smell")(d => s"${said(d)}: ${why(b)}")}")) ++
        h.family.bases.map(b => line(if (h.forwardingBases.contains(b)) "forwarding-base" else "base", b.where, b.id)) ++
        h.family.members.map(m => line("member", m.where, s"${label(m)} (${kind(m)})")) ++
        h.clones.map(c => line("clone", c.copies.map { case (t, from, to) => s"${t.path}:$from-$to" }.mkString(" "), s"${c.tokens} tokens over ${c.members.size} members")) ++
        h.concepts.map(c => line("concept", c.copies.map { case (t, helper) => s"${t.path}:${helper.line}" }.mkString(" "), s"${c.name} in ${c.members.size} members")) ++
        h.bypassing.map(b => line("bypass", b.where, s"${label(b)} wraps the family's type but extends ${b.parents.mkString(", ")}, not ${h.forwardingBases.map(_.name).mkString(" / ")}")) ++
        h.overLimit.map { case (t, o) => line("over-limit", s"${t.path}:${o.line}", s"${label(t)}.${o.name}: ${o.what}") } ++
        h.drifting.map(d => line("drift", d.fakes.map(_.where).mkString(" "), s"${d.shape}: ${d.fakes.map(label).mkString(", ")} (test) copy ${d.production.map(label).mkString(", ")} (production)"))
    }
}
