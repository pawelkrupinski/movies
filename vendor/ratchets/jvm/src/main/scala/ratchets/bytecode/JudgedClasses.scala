package ratchets.bytecode

import ratchets.bytecode.MixedEffects.{Rules, Source}

/** THE CLASSES THE EFFECT RULES JUDGE: those of a source that is neither an adapter nor a composition root of the rules, and of a
  * top-level type that is no adapter by its shape ([[MixedEffects.shapedAdapters]]).
  */
private[bytecode] object JudgedClasses {

  /** Each judged class with its source. `shaped`: the top-level types that are adapters by their shape. */
  def of(sources: Seq[Source], rules: Rules, shaped: Set[String]): Seq[(Source, ClassReferences.Compiled)] =
    for {
      s <- sources if !rules.isAdapter(s.path) && !rules.isRoot(s.path)
      c <- s.classes if !shaped(MixedEffects.topOf(c.name))
    } yield (s, c)
}
