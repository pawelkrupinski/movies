package tools.costs

/**
 * Heap a structure HOLDS once built — not what building it allocated ([[AllocationMeter]]): the heap in use after full
 * collections before and after `build`, its result kept reachable across the second reading. Coarse (the collector's
 * own bookkeeping moves it by some KB), so it measures structures of megabytes against a `ceiling` budget
 * ([[PerformanceBudgets]]), or a measurement tool prints it.
 */
object HeapMeter {

  /** `build`'s value and the bytes of heap it holds. */
  def retained[A](build: => A): (A, Long) = {
    val before = used()
    val built  = build
    val after  = used()
    java.lang.ref.Reference.reachabilityFence(built)
    (built, after - before)
  }

  /** The heap in use after three full collections. */
  def used(): Long = {
    val runtime = Runtime.getRuntime
    (1 to 3).foreach(_ => System.gc())
    runtime.totalMemory - runtime.freeMemory
  }
}
