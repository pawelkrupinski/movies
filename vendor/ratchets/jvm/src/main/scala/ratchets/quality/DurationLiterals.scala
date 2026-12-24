package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE MAGIC DURATIONS (`magic-duration`): a duration written with a number (`30.seconds`, `5.minutes`,
  * `Duration(5, TimeUnit.SECONDS)`, `FiniteDuration(5, ...)`, `Duration.ofSeconds(5)`, `Duration.ofMillis(...)`) anywhere
  * but as the whole right-hand side of a `val` (or `final val`, `private val`, `lazy val`) that names it. A duration built from a
  * name (`timeout.seconds`, `Duration(config.value, unit)`) is not a literal and not counted; `def` bodies, arguments
  * and comparisons holding a literal are.
  */
object DurationLiterals {

  private val Units = Set(
    "nano", "nanos", "nanosecond", "nanoseconds", "micro", "micros", "microsecond", "microseconds", "milli", "millis",
    "millisecond", "milliseconds", "second", "seconds", "minute", "minutes", "hour", "hours", "day", "days")
  private val JavaFactories = Set("ofNanos", "ofMillis", "ofSeconds", "ofMinutes", "ofHours", "ofDays")
  private val Constructors = Set("Duration", "FiniteDuration")

  /** Every duration literal of a source not named by a val, in tree order. */
  def of(tree: Tree): Seq[Safety.Finding] = {
    val nodes = SourceRules.code(tree)
    val named = nodes.collect { case val_ : Defn.Val if isLiteral(val_.rhs) => span(val_.rhs) }.toSet
    nodes.filter(n => isLiteral(n) && !named(span(n))).map(n => Safety.Finding(SourceRules.lineOf(n), n.syntax))
  }

  private def span(tree: Tree): (Int, Int) = (tree.pos.start, tree.pos.end)

  private def isNumber(tree: Tree): Boolean = tree match {
    case _: Lit.Int | _: Lit.Long | _: Lit.Double | _: Lit.Float => true
    case _                                                       => false
  }

  private def isLiteral(tree: Tree): Boolean = tree match {
    case Term.Select(number, Term.Name(unit)) => isNumber(number) && Units(unit)
    case Term.ApplyInfix.After_4_6_0(number, Term.Name(unit), _, args) => isNumber(number) && Units(unit) && args.values.isEmpty
    case Term.Apply.After_4_6_0(fun, arguments) =>
      arguments.values.headOption.exists(isNumber) && SourceRules.lastName(fun).exists(name => Constructors(name) || JavaFactories(name))
    case _ => false
  }
}
