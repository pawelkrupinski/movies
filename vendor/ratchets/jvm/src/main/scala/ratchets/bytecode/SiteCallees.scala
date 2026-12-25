package ratchets.bytecode

/** Which method an effect site's call runs, told by its descriptor ([[MixedEffects.Site]]'s `callee`): of two overloads of
  * one name, the one the call names.
  */
private[bytecode] object SiteCallees {

  /** The descriptors a call at `line` of `m` is made with; a `()`-named call (one taking no argument) only those taking none. */
  def descriptorsOf(m: ClassReferences.Method, call: String, line: Int): Set[String] = {
    val all = m.siteDescriptors.getOrElse((call.stripSuffix("()"), line), Set.empty)
    if (call.endsWith("()")) all.filter(_.startsWith("()")) else all
  }

  /** Where each overload a site's first method may be is (`path:line`, [[Site]]'s `callee`): one site an overload the
    * call's descriptors name, or the one empty callee when that method's name has one method.
    */
  def at(index: EffectIndex, pathOf: Map[String, String], reaches: String, descriptors: Set[String]): Seq[String] = {
    val steps = reaches.split(" -> ").toSeq
    val first = steps.headOption.getOrElse(reaches).stripSuffix("()")
    val hash = first.indexOf('#')
    val placed =
      if (steps.size < 2 || hash < 0) Nil
      else {
        val owner = first.substring(0, hash)
        // an overload making no call has no line (0): no method holding effect sites, so the call reaches none
        index.overload(owner, first.substring(hash + 1), descriptors).map(o => s"${pathOf.getOrElse(owner, "")}:${o.lines._1}")
      }
    if (placed.isEmpty) Seq("") else placed.distinct
  }
}
