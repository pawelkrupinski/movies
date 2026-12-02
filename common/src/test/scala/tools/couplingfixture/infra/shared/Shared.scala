package tools.couplingfixture.infra.shared

// The helpers CouplingSpec declares infrastructure: stand-ins for SerialRunner and the like.

/** A helper holding state, as SerialRunner does: a collaborator by the rules, infrastructure by the owner's decision. */
final class Gate {
  private val open = new java.util.concurrent.atomic.AtomicBoolean(false)
  def flip(): Boolean = open.getAndSet(true)
}

/** A pure helper with more logic than a data type may hold. */
object Busy {
  def a(x: Int): Int = if (x > 1) x else 1
  def b(x: Int): Int = if (x > 2) x else 2
  def c(x: Int): Int = if (x > 3) x else 3
  def d(x: Int): Int = if (x > 4) x else 4
  def e(x: Int): Int = if (x > 5) x else 5
}
