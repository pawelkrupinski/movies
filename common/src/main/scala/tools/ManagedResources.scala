package tools

import java.util.concurrent.{ConcurrentLinkedDeque, ExecutorService, TimeUnit}

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import play.api.Logging

/**
 * What a composition root built that must be shut: every executor, scheduler and closeable the wiring
 * creates registers here as it is created, and the root's `stop()` closes them all, in reverse order of
 * creation, before its Mongo connection closes.
 *
 * The class of bug this closes: a pool the wiring built and `stop()` never named — the identity
 * model's scheduler and prefetch pool, a trace store per rebuild, the debug dashboard's children, the
 * scrape's adaptive-timeout pool — each found and fixed (or not) one at a time, by adding a line to a
 * hand-kept list. Registering at the creation site makes forgetting impossible to spell, and a lazy
 * member never created is never forced into existence just to be shut. `NoUnmanagedWiringExecutorSpec`
 * fails the build on a wiring executor created without registering.
 *
 * How to use, in a wiring member — register where the thing is built, in the same expression:
 * {{{
 * lazy val pool    = managedResources.executor("enrichment")(DaemonExecutors.boundedEC("enrichment", 4))
 * lazy val reaper  = managedResources.stopping(new SomeReaper(…))            // a tools.Stoppable
 * lazy val client  = managedResources.register("http", newClient())(_.close()) // anything else closeable
 * }}}
 * and call `closeAll()` from the root's `stop()`.
 */
final class ManagedResources(stopwatch: Stopwatch, grace: FiniteDuration = ManagedResources.Grace) extends Logging {
  // `close` is handed what is left of the stop's grace.
  private final case class Held(name: String, resource: AnyRef, close: FiniteDuration => Unit, terminated: () => Boolean)

  private val held     = new ConcurrentLinkedDeque[Held]()
  private val shut     = new ConcurrentLinkedDeque[Held]()
  private val closing = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** `executor`, shut (interrupting what runs, then waiting for what is left of the grace) by [[closeAll]].
   *  What it still held queued is cancelled, never run: left incomplete, a thread waiting on one of
   *  those tasks (an `invokeAll`) waited forever. */
  def executor[E <: ExecutorService](name: String)(executor: E): E =
    hold(Held(name, executor, left => {
      executor.shutdownNow().forEach(DaemonExecutors.cancelUnrun)
      executor.awaitTermination(left.toMillis, TimeUnit.MILLISECONDS); ()
    }, () => executor.isTerminated), executor)

  /** `service`, stopped by [[closeAll]] — a reaper, census or cache that owns its own scheduler. */
  def stopping[A <: tools.Stoppable](service: A): A =
    hold(Held(service.getClass.getSimpleName, service, left => service.stopWithin(left), () => true), service)

  /** Each of `services` (an `Option` of one, a `Seq` of several), stopped by [[closeAll]]. */
  def stoppingEach[C <: IterableOnce[tools.Stoppable]](all: C): C = {
    all.iterator.foreach(stopping); all
  }

  /** Whether `resource` (by identity) is registered — for the specs. */
  def holds(resource: AnyRef): Boolean = (held.toArray(Array.empty[Held]) ++ shut.toArray(Array.empty[Held])).exists(_.resource eq resource)

  /** `resource`, closed by `close` in [[closeAll]]. */
  def register[A <: AnyRef](name: String, resource: A)(close: A => Unit): A =
    hold(Held(name, resource, _ => close(resource), () => true), resource)

  private def hold[A](entry: Held, resource: A): A = {
    held.push(entry)
    // Created while — or after — the root stops: shut at once rather than left running.
    if closing.get then closeAll()
    resource
  }

  /** Close everything registered, newest first; one that fails is logged and the rest still close.
   *  The grace is ONE budget for the whole stop, not one per executor: the pod's stop window is fixed
   *  (web: 30 s less a 15 s preStop), and N executors whose tasks ignore their interrupt held it
   *  N x grace, past the SIGKILL and before the root ever reached its Mongo close. */
  def closeAll(): Unit = {
    closing.set(true)
    val started = stopwatch.start()
    Iterator.continually(Option(held.poll())).takeWhile(_.isDefined).flatten.foreach { entry =>
      try entry.close((grace - started.elapsed).max(Duration.Zero))
      catch { case NonFatal(e) => logger.warn(s"closing ${entry.name} failed: $e", e) }
      shut.push(entry)
    }
  }

  /** The registered resources not yet shut down — for the specs. */
  def unterminated: Seq[String] =
    (held.toArray(Array.empty[Held]) ++ shut.toArray(Array.empty[Held])).toSeq.filterNot(_.terminated()).map(_.name)

  /** How many are registered and not yet closed — for the specs. */
  def open: Int = held.size
}

object ManagedResources {
  /** How long a closing executor's tasks get to answer their interrupt before the stop moves on. */
  val Grace: FiniteDuration = 5.seconds
}
