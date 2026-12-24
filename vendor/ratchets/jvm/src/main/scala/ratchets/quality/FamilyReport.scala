package ratchets.quality

import ratchets.quality.Families.{Family, Health, Limits}
import ratchets.quality.FamilyTypes.TypeDef

/** The words behind a family's score ([[Families]]; ported from the earlier tool's `quality.FamilyReport`, 2026-12-15): the ranked
  * table the report prints and the lines `bin/ratchet-explain family <root>` will read. Every family names its DOMINANT
  * component -- the one giving the most smell points --, why (the shapes behind it) and its top contributing members,
  * so a reader sees at once whether a high score is a real smell or a measure's artefact.
  */
object FamilyReport {

  /** The families the report's table shows. */
  val Shown: Int = 10

  /** The members shown as a family's top contributors. */
  val Contributors: Int = 3

  /** A component's name as a reader says it (`family-concepts` is "concepts"). */
  def said(kind: String): String = kind.stripPrefix("family-")

  /** Each member's smell points -- 2 for every clone group, concept or bypass it is in, 1 for each method past a limit,
    * 3 for every shape it copies as a fake --, the highest first, members with none left out.
    */
  def contributors(h: Health): Seq[(TypeDef, Int)] = {
    val shares = h.clones.flatMap(_.members.map(_ -> 2)) ++ h.concepts.flatMap(_.members.map(_ -> 2)) ++
      h.bypassing.map(_ -> 2) ++ h.overLimit.map((m, _) => m -> 1) ++ h.drifting.flatMap(_.fakes.map(_ -> 3))
    shares.groupMapReduce(_._1)(_._2)(_ + _).toSeq.sortBy((m, points) => (-points, m.path, m.startLine))
  }

  /** Why the dominant component scores: the shapes behind it, briefly. */
  def why(h: Health): String = h.dominant match {
    case None                  => "no smell"
    case Some("family-clones") =>
      val largest =
        h.clones.sortBy(c => (-c.members.size, -c.tokens)).take(2).map(c => s"${c.tokens} tokens x${c.members.size}")
      s"${h.cloneCount} clones holding logic among ${h.judged} judged members (${largest.mkString(", ")})"
    case Some("family-concepts") =>
      val names = h.concepts.sortBy(c => (-c.members.size, c.name)).take(4).map(c => s"${c.name} x${c.members.size}")
      s"${h.conceptCount} helpers repeated across members (${names.mkString(", ")})"
    case Some("family-bypass") =>
      s"${h.bypassing.size} of ${h.wrapping.size} wrapping members bypass ${h.forwardingBases.map(_.name).mkString(" / ")} " +
        s"(${h.bypassing.take(2).map(label).mkString(", ")})"
    case Some("family-over-limit") =>
      val first = h.overLimit.take(2).map((m, o) => s"${label(m)}.${o.name} ${o.what}")
      s"${h.overLimit.size} methods past a limit (${first.mkString(", ")})"
    case Some(_) =>
      val first = h.drifting.take(2).map(d => s"${d.shape} in ${d.fakes.map(label).mkString("/")}")
      s"${h.drift} shapes a fake re-implements (${first.mkString(", ")})"
  }

  /** The family measured under each of its bases holding `minimum` members or more -- the findings whose members lie
    * within the base's subtree, at the same density -- the largest first: which branch of a big family the smell sits
    * in.
    */
  def breakdown(h: Health, minimum: Int): Seq[Health] =
    h.family.bases
      .map { base =>
        val below = Families.descendantsWithin(base, h.family).filterNot(_ == base)
        val inside = below.toSet
        def within(members: Seq[TypeDef]): Boolean = members.count(inside) > 1
        val family =
          Family(base, below.filter(_.shape.isAbstract), below.filterNot(_.shape.isAbstract), h.family.contract)
        Health(
          family,
          h.clones.filter(c => within(c.members)),
          h.concepts.filter(c => within(c.members)),
          h.bypassing.filter(inside),
          h.forwardingBases,
          h.overLimit.filter((m, _) => inside(m)),
          h.drifting.filter(d => (d.fakes ++ d.production).exists(inside)),
          h.wrapping.filter(inside)
        )
      }
      .filter(_.members >= minimum)
      .sortBy(b => (-b.members, b.family.root.id))

  /** A member as a reader names it: its simple name, an anonymous one by its parents. */
  def label(t: TypeDef): String =
    if (t.name.isEmpty) s"new ${t.parents.mkString(" with ")}@${t.path.substring(t.path.lastIndexOf('/') + 1)}:${t.startLine}" else t.name

  /** One line for each family past the score limit, naming its rows and what to fix first. */
  def pastLines(healths: Seq[Health], limits: Limits): Seq[String] =
    Families.past(healths, limits).map { h =>
      val rows = (s"family ${h.score}" +: h.components.filter(_._2 > 0).map((k, v) => s"$k $v")).mkString(", ")
      val first = contributors(h).take(Contributors).map((m, p) => s"${label(m)} ${m.where} ($p)")
      s"family ${h.family.root.id} past ${limits.score} (rows: $rows): " +
        s"${h.dominant.fold("no smell")(d => s"${said(d)}: ${why(h)}")}; fix first: ${first.mkString(", ")}"
    }

  /** The top families with their components. */
  def report(healths: Seq[Health], limits: Limits, shown: Int): Seq[String] = {
    val all = Families.ranked(healths, limits)
    Seq(
      "",
      "## Families of implementations",
      "",
      s"${all.size} families of ${limits.minimum}+ members (${limits.minimumCloned}+ when two share a clone); " +
        s"${Families.past(healths, limits).size} past the score limit ${limits.score}.",
      "Smell = 3 x drift + 2 x (clones + concepts) + over-limit, each a count of DISTINCT shapes holding logic;",
      "score = round(100 x smell / max(judged, 10) + 20 x bypassing / wrapping), judged = the members less the " +
        "scenario-data stubs.",
      "",
      "| family | score | smell | members (judged/prod/scenario) | clones | concepts | bypass | over-limit | drift | " +
        "dominant | why | top members |",
      "|---|---|---|---|---|---|---|---|---|---|---|---|"
    ) ++ all.take(shown).map { h =>
      val top = contributors(h).take(Contributors).map((m, p) => s"${label(m)} $p").mkString(", ")
      s"| `${h.family.root.id}` | ${h.score} | ${h.smell} | ${h.members} (${h.judged}/${h.production}/${h.scenario}) | " +
        s"${h.cloneCount} | ${h.conceptCount} | ${h.bypassing.size} | ${h.overLimit.size} | ${h.drift} | " +
        s"${h.dominant.fold("-")(said)} | ${why(h)} | $top |"
    }
  }

  /** One `family<TAB><root><TAB><what><TAB><where><TAB><detail>` line for each finding behind a measured family: its
    * score, dominant component and top contributors first.
    */
  def explained(healths: Seq[Health], limits: Limits): Seq[String] =
    Families.ranked(healths, limits).flatMap { h =>
      val key = h.family.root.id
      scoreLines(h, key, limits) ++ structureLines(h, key) ++ findingLines(h, key)
    }

  private def line(key: String, what: String, where: String, detail: String) = s"family\t$key\t$what\t$where\t$detail"

  private def kind(t: TypeDef) = if (t.production) "production" else if (t.scenario) "test, scenario data" else "test"

  /** The score, the dominant component, the top contributors and each branch's own score. */
  private def scoreLines(h: Health, key: String, limits: Limits): Seq[String] =
    Seq(
      line(
        key,
        "score",
        h.family.root.where,
        s"${h.score}: smell ${h.smell} over ${h.judged} judged of ${h.members} members (${h.production} " +
          s"production, ${h.scenario} scenario-data stubs), bypass ${h.bypassing.size} of ${h.wrapping.size} " +
          s"wrappers; " + h.contributions.map((k, c) => f"${said(k)} $c%.0f").mkString(", ")
      ),
      line(key, "dominant", h.family.root.where, s"${h.dominant.fold("none")(said)}: ${why(h)}")
    ) ++
      contributors(h)
        .take(Contributors)
        .map((m, p) => line(key, "contributor", m.where, s"${label(m)} (${kind(m)}): $p points")) ++
      breakdown(h, limits.minimum).map(b =>
        line(
          key,
          "branch",
          b.family.root.where,
          s"${b.family.root.name}: score ${b.score}, smell ${b.smell} over ${b.judged} judged of ${b.members} " +
            s"members; ${b.dominant.fold("no smell")(d => s"${said(d)}: ${why(b)}")}"
        ))

  /** The family's bases and members. */
  private def structureLines(h: Health, key: String): Seq[String] =
    h.family.bases.map(b =>
      line(key, if (h.forwardingBases.contains(b)) "forwarding-base" else "base", b.where, b.id)) ++
      h.family.members.map(m => line(key, "member", m.where, s"${label(m)} (${kind(m)})"))

  /** The clones, concepts, bypassing wrappers, over-limit members and drifting fakes. */
  private def findingLines(h: Health, key: String): Seq[String] = {
    val forwarding = h.forwardingBases.map(_.name).mkString(" / ")
    h.clones.map(c =>
      line(
        key,
        "clone",
        c.copies.map(copy => s"${copy.member.path}:${copy.startLine}-${copy.endLine}").mkString(" "),
        s"${c.tokens} tokens over ${c.members.size} members"
      )) ++
      h.concepts.map(c =>
        line(
          key,
          "concept",
          c.copies.map((t, helper) => s"${t.path}:${helper.line}").mkString(" "),
          s"${c.name} in ${c.members.size} members")) ++
      h.bypassing.map(b =>
        line(
          key,
          "bypass",
          b.where,
          s"${label(b)} wraps the family's type but extends ${b.parents.mkString(", ")}, not $forwarding")) ++
      h.overLimit.map((t, o) => line(key, "over-limit", s"${t.path}:${o.line}", s"${label(t)}.${o.name}: ${o.what}")) ++
      h.drifting.map(d =>
        line(
          key,
          "drift",
          d.fakes.map(_.where).mkString(" "),
          s"${d.shape}: ${d.fakes.map(label).mkString(", ")} (test) copy ${d.production.map(label).mkString(", ")} " +
            "(production)"
        ))
  }
}
