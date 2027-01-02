package services.identity

import scala.collection.mutable

import models.ListingKey

/** How the identity model's update cuts its work into regions and resolves them ([[IncrementalResolver]]): units of
 *  listings packed into bounded batches, and the batches resolved in order, on the calling thread or side by side. */
private[identity] object Regions {

  /** A region still resolving this long after its batch failed and interrupted it is an ERROR. */
  private val RegionOverdueAfter = scala.concurrent.duration.DurationInt(1).minute

  /** The root of `i`'s set in the union-find `parent`, the path to it compressed. */
  private[identity] def rootOf(parent: Array[Int], i: Int): Int = {
    @scala.annotation.tailrec def top(r: Int): Int = if parent(r) == r then r else top(parent(r))
    @scala.annotation.tailrec def compress(j: Int, r: Int): Unit = if parent(j) != r then { val up = parent(j); parent(j) = r; compress(up, r) }
    val r = top(i)
    compress(i, r)
    r
  }

  /** `units` — each a set of listings resolved together, never split — merged where they overlap
   *  and packed, smallest first, into batches of at most `limit` listings (a unit larger alone). */
  def pack(handed: Seq[Set[ListingKey]], limit: Int): Seq[Set[ListingKey]] = {
    // Indexed: the merge reads units by index, and an update hands them over as a list.
    val units = handed.toIndexedSeq
    // Overlapping units merged by a union-find over their indices, each listing naming the first unit holding it.
    val parent = Array.tabulate(units.size)(identity)
    def root(i: Int): Int = Regions.rootOf(parent, i)
    val firstUnit = mutable.HashMap.empty[ListingKey, Int]
    units.zipWithIndex.foreach { case (unit, i) =>
      unit.foreach(key => firstUnit.get(key).fold(firstUnit(key) = i)(other => parent(root(i)) = root(other)))
    }
    val merged = units.indices.groupMapReduce(root)(units(_))(_ ++ _).values.toSeq
    // Smallest first, ties by smallest listing: the packing is a function of the units, not of their order.
    val byFirst = ListingKey.ordering
    merged.map(unit => (unit.size, unit.min(using byFirst), unit)).sortWith { case ((sa, fa, _), (sb, fb, _)) =>
      sa < sb || (sa == sb && byFirst.lt(fa, fb)) }.map(_._3)
      .foldLeft(Vector.empty[Set[ListingKey]]) { (batches, unit) =>
        batches match {
          case before :+ open if open.size + unit.size <= limit => before :+ (open ++ unit)
          case _                                                => batches :+ unit
        }
      }
  }

  /** `f` of each of `items`, in their order: on the calling thread, or on at most `threads` threads of a pool made for the call (DaemonExecutors' bounded one)
   *  (each item's work its own; the results gathered in order, the first failure thrown). */
  private[identity] def inOrder[A, B](items: Seq[A], threads: Int)(f: A => B): Seq[B] =
    poolWidth(items.size, threads) match {
      case None        => items.map(f)
      case Some(width) =>
        tools.ExecutorLoan("identity-regions", tools.DaemonExecutors.boundedEC("identity-regions", width), tools.LoanEnd.Interrupt,
          RegionOverdueAfter) { pool =>
          items.map(item => pool.submit(() => f(item))).map { future =>
            try future.get() catch { case e: java.util.concurrent.ExecutionException => throw cause(e) }
          }
        }
    }

  /** The threads a pool for `count` items gets, none where one thread or one item runs on the calling thread. */
  private[identity] def poolWidth(count: Int, threads: Int): Option[Int] =
    Option.when(threads > 1 && count >= 2)(math.min(threads, count))

  /** What a failed item threw: the exception it failed with, else the wrapper itself. */
  private def cause(e: java.util.concurrent.ExecutionException): Throwable = Option(e.getCause).getOrElse(e)
}
