package services.identity.measures

/** One measurement: a category, a number, or missing (with which side is missing). */
sealed trait Measure derives CanEqual {
  /** Is it the measurement of a fact one side does not state? */
  def isMissing: Boolean = this match {
    case _: Measure.Missing => true
    case _                  => false
  }
}
object Measure {
  final case class Category(value: String) extends Measure
  final case class Number(value: Double) extends Measure
  final case class Missing(side: String) extends Measure
}
