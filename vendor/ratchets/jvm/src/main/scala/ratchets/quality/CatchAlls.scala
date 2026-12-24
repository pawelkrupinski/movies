package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE CATCH-ALL HANDLERS (`catch-all`): an arm that catches every error, in a handler block only: a `catch`, or the
  * partial function of `.recover`, `.recoverWith`, `.handle`, `.handleWith` or `.catchSome`. The arm's pattern is `_`,
  * a bare variable (`case e`), or a variable or wildcard typed `Throwable` (`case _: Throwable`, `case e: Throwable`,
  * also `java.lang.Throwable`); `NonFatal(_)`, a named exception type, `Exception` and a guarded arm are narrower and
  * not counted, and a `case _ =>` of an ordinary `match` never is.
  *
  * Blind spots, stated: a ZIO `.catchAll` / `.catchAllCause` / cats `.handleError` take a function, not an arm list, and
  * whether it catches a `Throwable` depends on a type the parsed source does not hold, so they are not read.
  */
object CatchAlls {

  private val Handlers = Set("recover", "recoverWith", "handle", "handleWith", "catchSome")

  /** Every catch-all arm of a source, in tree order. */
  def of(tree: Tree): Seq[Safety.Finding] =
    SourceRules.code(tree).flatMap(handlerCases).filter(arm => arm.cond.isEmpty && catchesEverything(arm.pat)).map { arm =>
      Safety.Finding(SourceRules.lineOf(arm), s"catch-all arm `case ${arm.pat.syntax}`")
    }

  /** The arms of a handler block: a catch, or the partial function handed to a recover-like call. */
  private def handlerCases(node: Tree): Seq[Case] = node match {
    case attempt: Term.Try => attempt.catchClause.toSeq.flatMap(_.cases)
    case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(name)), arguments) if Handlers(name) =>
      arguments.values.flatMap {
        case function: Term.PartialFunction                   => function.cases
        case Term.Block(List(function: Term.PartialFunction)) => function.cases
        case _                                                => Nil
      }
    case _ => Nil
  }

  private def catchesEverything(pattern: Pat): Boolean = pattern match {
    case _: Pat.Wildcard | _: Pat.Var => true
    case Pat.Typed(_: Pat.Wildcard | _: Pat.Var, tpe) => isThrowable(tpe)
    case _                           => false
  }

  private def isThrowable(tpe: Type): Boolean = tpe match {
    case Type.Name("Throwable")                 => true
    case Type.Select(_, Type.Name("Throwable")) => true
    case _                                      => false
  }
}
