package quality.valueclassshapes

final case class ShapeWeight(value: String) extends AnyVal
final case class ShapeFee(value: BigDecimal) extends AnyVal

opaque type ShapeId = String
object ShapeId {
  def apply(value: String): ShapeId = value
  extension (id: ShapeId) def value: String = id
}

/** Every lambda shape quality.ValueClassLambdas judges, as code that runs: `crashing` throws ClassCastException on the compiler
 *  that builds movies (Scala 3.10.1, measured 2026-12-17), `working` does not. ValueClassLambdasSpec runs both lists and reads
 *  this file to hold the measure to flag exactly the lines ending `// crash` -- so the measure cannot drift from the compiler
 *  without a test failing (a compiler that fixes the bug fails the first list: retire the measure then). The one source the
 *  measure never reads (ValueClassLambdas.ShapesPath): it is the crashing shape on purpose. */
object ValueClassShapes {

  type Show = String => Int

  // format: off
  /** A plain constructor parameter is a parameter. */
  final class FromParameter(g: String => Int) {
    def go(ws: List[ShapeWeight]): List[Int] = ws.map(w => g(w.value)) // crash
  }

  /** A `val` constructor parameter is a member, and a member works. */
  final class FromMember(val g: String => Int) {
    def go(ws: List[ShapeWeight]): List[Int] = ws.map(w => g(w.value))
  }

  /** An object's `val` and method are members. */
  object Members {
    val size: String => Int = _.length
    def method(text: String): Int = text.length
    def viaMember(ws: List[ShapeWeight]): List[Int] = ws.map(w => size(w.value))
    def viaMethod(ws: List[ShapeWeight]): List[Int] = ws.map(w => method(w.value))
  }

  private def weights: List[ShapeWeight] = List(ShapeWeight("ab"), ShapeWeight("c"))
  private def fees: List[ShapeFee] = List(ShapeFee(BigDecimal(1)), ShapeFee(BigDecimal(2)))
  private def ids: List[ShapeId] = List(ShapeId("ab"))

  def crashing(f: String => Int, add: (BigDecimal, BigDecimal) => BigDecimal, show: Show): Seq[(String, () => Any)] = {
    val local: String => Int = _.length
    val inferred = (text: String) => text.length
    Seq(
      "parameter" -> (() => weights.map(w => f(w.value))), // crash
      "parameter apply" -> (() => weights.map(w => f.apply(w.value))), // crash
      "typed lambda parameter" -> (() => weights.map((w: ShapeWeight) => f(w.value))), // crash
      "alias to a function type" -> (() => weights.map(w => show(w.value))), // crash
      "local val" -> (() => weights.map(w => local(w.value))), // crash
      "local val of a lambda" -> (() => weights.map(w => inferred(w.value))), // crash
      "Option.map" -> (() => weights.headOption.map(w => f(w.value))), // crash
      "foreach" -> (() => weights.foreach(w => f(w.value))), // crash
      "two parameters" -> (() => fees.lazyZip(fees).map((a, b) => add(a.value, b.value))), // crash
      "for yield" -> (() => for (w <- weights) yield f(w.value)), // crash
      "for with a guard" -> (() => for (w <- weights if w.value.nonEmpty) yield f(w.value)), // crash
      "braced lambda" -> (() => weights.map { w => f(w.value) }), // crash
      "constructor parameter" -> (() => new FromParameter(f).go(weights)) // the lambda is in FromParameter
    )
  }

  def working(f: String => Int, add: (BigDecimal, BigDecimal) => BigDecimal): Seq[(String, () => Any)] = Seq(
    "object member val" -> (() => Members.viaMember(weights)),
    "object method" -> (() => Members.viaMethod(weights)),
    "val constructor parameter" -> (() => new FromMember(f).go(weights)),
    "pattern" -> (() => weights.map { case ShapeWeight(v) => f(v) }),
    "val first in a block" -> (() => weights.map { w => val v = w.value; f(v) }),
    "call then more" -> (() => weights.map(w => f(w.value) + 1)),
    "wrapped" -> (() => weights.map(w => Some(f(w.value)))),
    "unwrapped first" -> (() => weights.map(_.value).map(f)),
    "not every argument unwrapped" -> (() => fees.lazyZip(fees).map((a, b) => add(a.value, b.value + 1))),
    "an opaque id, typed" -> (() => ids.map((id: ShapeId) => f(id.value)))
  )
  // format: on
}
