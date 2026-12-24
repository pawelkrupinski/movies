package ratchets.bytecode

import ratchets.bytecode.ExemptionSlack.{Cut, Slack, Use}

/** The markdown of [[ExemptionSlack.report]]: the summary, then one section per class with a line for each collaborator
  * and the cuts suggested and withheld.
  */
private[bytecode] object ExemptionSlackText {

  def report(slacks: Seq[Slack], why: String => String, limit: Int, preface: Seq[String]): String = {
    if (slacks.isEmpty) throw new IllegalArgumentException("no exempt or frozen class was read: nothing measured")
    val blocks = slacks.sortBy(s => (s.after - s.fanOut, s.cls)).flatMap(s => "" +: classBlock(s, limit, why))
    (Seq("# Exemption slack", "", summary(slacks, limit)) ++ (if (preface.nonEmpty) "" +: preface else Nil) ++ blocks)
      .mkString("\n") + "\n"
  }

  private def estimate(s: Slack): String =
    s"${s.fanOut} -> ${if (s.folds) "fold away" else s.after.toString}" +
      (if (s.suggested.isEmpty) "" else s", sum ${if (s.sum > 0) "+" else ""}${s.sum}")

  private def summary(slacks: Seq[Slack], limit: Int): String = {
    val within = slacks.filter(_.after <= limit)
    s"Every fan-out exemption naming one class and every frozen `fanout` row: its collaborators, which of them " +
      s"it could give up, and its estimated fan-out after that cut, with the summed fan-out's change (the class's " +
      s"and every class the cut adds to; a cut whose sum does not fall is not suggested). ${slacks.size} classes " +
      s"read (${slacks.count(_.source != ExemptionSlack.Frozen)} exemptions, ${slacks.count(_.source == ExemptionSlack.Frozen)} frozen rows); " +
      s"${within.size} would come within the limit ($limit)" +
      (if (within.isEmpty) "."
       else ": " + within.map(s => s"`${BinaryNames.simple(s.cls)}` ${estimate(s)}").mkString(", ") + ".")
  }

  /** One class's section: its heading, each collaborator's line, and the cuts suggested and withheld. */
  private def classBlock(s: Slack, limit: Int, why: String => String): Seq[String] = {
    val verdict =
      if (s.after > limit) ""
      else
        s.source match {
          case ExemptionSlack.Exempted(_) => " (within the limit: the exemption may be stale)"
          case ExemptionSlack.Frozen      => " (within the limit: a candidate cut)"
        }
    def listed(cuts: Seq[Cut]): String = cuts.map(c => s"${c.description} (${c.effect})").mkString("; ")
    Seq(s"## `${s.cls}`, ${s.source.label}: ${estimate(s)}$verdict", "") ++ s.uses.map(useLine(s, _, why)) ++ Seq(
      "",
      if (s.suggested.isEmpty) "Suggested cut: none found -- no cut lowers the summed fan-out."
      else s"Suggested cut (${estimate(s)}): ${listed(s.suggested)}.") ++
      (if (s.withheld.isEmpty) Nil
       else Seq(s"Not suggested (the summed fan-out does not fall): ${listed(s.withheld)}."))
  }

  private def useLine(s: Slack, u: Use, why: String => String): String = {
    val flags = flagsOf(s, u)
    val where = if (u.methods.isEmpty) "no method" else u.methods.toSeq.sorted.mkString(", ")
    s"- `${u.target}` (${why(u.target)}): $where${if (flags.isEmpty) "" else " -- " + flags.mkString("; ")}"
  }

  private def flagsOf(s: Slack, u: Use): Seq[String] =
    if (u.required.nonEmpty) u.required.map(r => s"**required** ($r): never cut").toSeq
    else if (u.ownState)
      Seq("own state: the class builds or keeps it itself -- no cut (wrapping it into a helper only moves it)")
    else
      Seq(
        Option.when(u.passThrough)("**pass-through**: only forwarded into a constructor or factory"),
        Option.when(u.buildsAnother)("**builds another**: used only while the class is built"),
        Option.when(u.builtHere)(
          "built here: constructed while the class is built (inject it instead; it stays counted)"),
        s.coUsed.find(_.contains(u.target)).map(g => s"**co-used** with ${ExemptionSlack.quoted(g.filter(_ != u.target))}"),
        s.through
          .find(_._1 == u.target)
          .map(b => s"**reached through** `${BinaryNames.simple(b._2)}`, which hands it out"),
        s.beside.find(_._1 == u.target).map(b => s"only beside `${BinaryNames.simple(b._2)}`")
      ).flatten
}
