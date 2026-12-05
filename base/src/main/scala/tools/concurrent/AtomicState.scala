package tools.concurrent

import java.util.concurrent.atomic.AtomicReference

/** One immutable value changed by compare-and-set: `modify` applies a PURE function to the current value and answers
 *  what it computed beside the next value, retrying on a lost race. The atomic contract of a read-modify-write over
 *  state no single concurrent collection holds (rows read, chosen and rewritten together), with no lock. */
final class AtomicState[S](initial: S) {
  private val ref = new AtomicReference[S](initial)

  def get: S = ref.get()

  /** `change` of the current value -- the next value and the answer -- applied atomically; `change` may run more than once. */
  @scala.annotation.tailrec
  def modify[A](change: S => (S, A)): A = {
    val current        = ref.get()
    val (next, answer) = change(current)
    if ((next.asInstanceOf[AnyRef] eq current.asInstanceOf[AnyRef]) || ref.compareAndSet(current, next)) answer
    else modify(change)
  }

  /** `change` of the current value applied atomically, when nothing is answered beside it; `change` may run more than once. */
  def update(change: S => S): Unit = modify(current => (change(current), ()))
}
