package ratchets.bytecode

import ratchets.bytecode.ClassReferences.Compiled
import ratchets.bytecode.Coupling.Collaborators.{ImplementedBy, any, byName, infrastructureType, isAbstractType, isModule, ownReason, worldCalls, worldModules}
import ratchets.config.Knowledge
import scala.collection.mutable

/** THE VERDICT OF EVERY PRODUCTION TYPE (what [[Coupling.Collaborators.classify]] returns): its name -> why it is a
  * collaborator. Three passes over the types, each reading what the one before left: the reasons a type has by itself
  * (a class file's own, an interface nothing implements), the types that reach the world through an object they read,
  * and then the fixpoint of the types that hold, read, extend or are implemented by a collaborator. A classifier is used
  * once: it holds the reasons found so far.
  */
private[bytecode] final class CollaboratorClassifier(
    compiled: Seq[Compiled],
    topOf: String => Option[String],
    knowledge: Knowledge,
    infrastructure: Set[String]) {

  private val all: Map[String, Compiled] = compiled.map(c => c.name -> c).toMap
  private val infra: String => Boolean = infrastructureType(infrastructure)
  // an infrastructure type is judged by no rule (it is never a collaborator), and a field of one is state
  private val byTop = byName(compiled.flatMap(c => topOf(c.name).filterNot(infra).map(_ -> c)))
  // each production abstract class's direct implementations
  private val implementations =
    byName(compiled.flatMap(c => (c.shape.superName +: c.shape.interfaces).filter(all.contains).map(_ -> c)))
  // the interfaces a lambda implements (a type class's `x => ...` instances, a `JsonBodyExample`): implemented,
  // by a function value -- data, which captures nothing a class does not count itself
  private val lambdaImplemented: Set[String] = compiled.flatMap(_.shape.lambdas).toSet
  private val reason = mutable.Map.empty[String, String]
  // a type -> the effect call it reaches
  private val effectful = mutable.Map.empty[String, String]

  def verdicts: Map[String, String] = {
    ownReasons()
    effectfulTypes()
    while (spreadEffects()) ()
    while (heldByCollaborators()) ()
    reason.toMap
  }

  private def collaborator(binary: String, from: String): Boolean =
    topOf(binary).exists(t => t != from && reason.contains(t))

  private def ownReasons(): Unit =
    byTop.foreach { case (top, classes) =>
      classes.iterator
        .flatMap(c => ownReason(c, all, knowledge, b => topOf(b).exists(infra)))
        .toSeq
        .headOption
        .foreach(r => reason(top) = r)
      classes.filter(isAbstractType).foreach(unimplemented(top, _))
    }

  private def unimplemented(top: String, abstractType: Compiled): Unit =
    if (!reason.contains(top) && implementations.getOrElse(abstractType.name, Nil).isEmpty && !lambdaImplemented(abstractType.name))
      reason(top) = s"an interface: ${abstractType.name} has no implementation"

  /** The types that read the world themselves: the first effect call each makes. */
  private def effectfulTypes(): Unit =
    byTop.foreach { case (top, classes) =>
      classes.iterator
        .flatMap(c => worldCalls(c).toSeq.sorted.find(any(knowledge.effectCalls)))
        .toSeq
        .headOption
        .foreach(call => effectful(top) = call)
    }

  // a class's reads of its own companion are the compiler's (a case class's `copy` and `apply` defaults, its
  // mirror) or a call the class makes itself, which its own class file shows: the companion is judged apart (an id's
  // `random()` makes `PaymentLinkId$` a collaborator, never the id a field holds)
  private def objectsRead(c: Compiled): Seq[String] =
    (worldModules(c).toSeq ++ c.shape.fields.flatMap(_.types).filter(t => all.get(t).exists(isModule)))
      .filter(_ != c.name + "$")
      .distinct
      .sorted

  /** One pass of the types reaching the world through an object they read; whether any did. */
  private def spreadEffects(): Boolean = {
    var spread = false
    byTop.foreach { case (top, classes) =>
      if (!effectful.contains(top))
        classes.iterator
          .flatMap(objectsRead)
          .flatMap(m => topOf(m).filter(t => t != top && effectful.contains(t)))
          .toSeq
          .headOption
          .foreach { t => effectful(top) = effectful(t); spread = true }
    }
    spread
  }

  /** One pass of the types made collaborators by what they hold, read, extend or are implemented by; whether any was. */
  private def heldByCollaborators(): Boolean = {
    var changed = false
    byTop.foreach { case (top, classes) =>
      if (!reason.contains(top))
        classes.iterator.flatMap(heldReason(_, top)).toSeq.headOption.foreach { why => reason(top) = why; changed = true }
    }
    changed
  }

  /** Why the class `c` of the type `top` makes it a collaborator: a field it holds, an object it reads, a parent or an
    * implementation that is one.
    */
  private def heldReason(c: Compiled, top: String): Option[String] =
    holds(c, top).orElse(readsObject(c, top)).orElse(extendsCollaborator(c, top)).orElse(implementedBy(c, top))

  private def holds(c: Compiled, top: String): Option[String] =
    c.shape.fields.iterator
      .flatMap(f =>
        f.types
          .filterNot(t => all.get(t).exists(isModule))
          .find(collaborator(_, top))
          .map(t => s"holds ${c.name}.${f.name}: $t"))
      .nextOption()

  // an object read passes on only its reading of the world: an object's private memo is no state of its caller's
  private def readsObject(c: Compiled, top: String): Option[String] =
    objectsRead(c)
      .find(m => collaborator(m, top) && topOf(m).exists(effectful.contains))
      .map(m => s"reads the object $m, which reaches ${topOf(m).map(effectful).getOrElse("")}")

  // a parent that is a collaborator by itself, not merely as a sibling's parent (`Fixed` beside `Live`)
  private def extendsCollaborator(c: Compiled, top: String): Option[String] =
    (c.shape.superName +: c.shape.interfaces)
      .find(p => collaborator(p, top) && topOf(p).exists(t => !reason(t).startsWith(ImplementedBy)))
      .map(p => s"extends $p")

  private def implementedBy(c: Compiled, top: String): Option[String] =
    if (isAbstractType(c))
      implementations.getOrElse(c.name, Nil).find(i => collaborator(i.name, top)).map(i => s"$ImplementedBy ${i.name}")
    else None
}
