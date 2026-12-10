package tools.mixedfixture

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant}

// MixedEffectsSpec's fixture: the shapes the Scala `mixed` measure tells apart (CLAUDE.md, "Side effects live at the
// leaves"), read from their class files. Each effect site's line is asserted by the marker comment on it.

/** A port, and its adapter: a leaf that implements it and reads the clock itself -- its calls are no sites. */
trait Stamps { def now(): Instant }
final class ClockStamps(clock: Clock) extends Stamps {
  def now(): Instant = { val at = clock.instant(); if (at.getEpochSecond > 0 && at.getNano >= 0) at else Instant.EPOCH }
}

/** An adapter that does other IO and stamps its own operation: a caller's call of it is a stamping site. */
trait Journal { def append(): Instant }
final class FileJournal(clock: Clock, path: Path) extends Journal {
  def append(): Instant = { if (Files.exists(path)) clock.instant() else Instant.EPOCH }
}
final class Journaling(journal: Journal) {
  def log(): Instant = journal.append() // site: stamping
}

/** A lifecycle trait is no port: an orchestrator implementing only it is no adapter, so its clock read is a site. A port
 *  inheriting an operation (`Relay` declares nothing itself) is one. */
trait Halting { def stop(): Unit }
final class Ticking(clock: Clock) extends Halting {
  def stop(): Unit = ()
  def tick(): Instant = clock.instant() // site: lifecycle only
}
trait Relay extends Stamps
final class RelayClock(clock: Clock) extends Relay {
  def now(): Instant = clock.instant()
}

/** The mixed shape: it reads through the port and decides in one method. */
final class MixedRefresher(stamps: Stamps) {
  def refresh(counts: Seq[Int]): Int = {
    val at = stamps.now() // site: port
    if (counts.isEmpty) 0 else if (at.getEpochSecond > 10) counts.sum else counts.size
  }
  /** Its effect inside a lambda: the lambda's call is a site on its own line. */
  def stamped(counts: Seq[Int]): Seq[Instant] = counts.map(_ => stamps.now()) // site: lambda
}

/** The split shape: a pure decision over values already read, and a thin orchestrator. */
object Refresh {
  def decide(counts: Seq[Int], at: Instant): Int = if (counts.isEmpty) 0 else if (at.getEpochSecond > 10) counts.sum else counts.size
}
final class SplitRefresher(stamps: Stamps) {
  def refresh(counts: Seq[Int]): Int = Refresh.decide(counts, stamps.now()) // site: orchestrator
}

/** A direct touch of the world, with no port: no adapter, so its call is a site. */
object Present {
  def nested(path: Path): Boolean = { val there = Files.exists(path); there && path.getNameCount > 1 } // site: direct
}

/** Logging only: an effect, never one that makes a method mixed. */
final class Noted(log: org.slf4j.Logger) {
  def note(counts: Seq[Int]): Int = { if (counts.isEmpty) log.info("none") else log.info("some"); counts.size }
}

/** A by-name argument: the clock read in `Dating.build`'s thunk runs where `Dated` evaluates it, so that is its site. */
final class Dated(today: => Instant) {
  def stamp(): Instant = today // site: evaluated
}
object Dating {
  def build(clock: Clock): Dated = new Dated(clock.instant())
}

/** An eager call is charged to its caller. */
object Eager {
  def at(clock: Clock): Instant = clock.instant() // site: eager
}

/** A by-name argument of a method runs at once, like a library combinator's: its caller's site, not the combinator's. */
object Guarding {
  def guarded[T](body: => T): T = body
  def guardedAt(clock: Clock): Instant = guarded(clock.instant()) // site: method argument
}

/** A task handed to a SerialRunner runs where the runner drains it, but its body is its definer's code: a site. */
object Tasked {
  def refresh(runner: tools.concurrent.SerialRunner, clock: Clock): Unit = runner.submit { clock.instant() } // site: task
}

/** A method building a thunk-taking object AND handing a task on: only the thunk is the built object's to evaluate. */
object TaskedAndDated {
  def build(runner: tools.concurrent.SerialRunner, clock: Clock): Dated = {
    runner.submit { clock.instant() } // site: task beside thunk
    new Dated(clock.instant())
  }
}

/** Executor-like hand-overs. */
object Handed {
  def executed(pool: java.util.concurrent.Executor, clock: Clock): Unit = pool.execute(() => clock.instant()) // site: executed
  def anonymous(pool: java.util.concurrent.Executor, clock: Clock): Unit =
    pool.execute(new Runnable { def run(): Unit = clock.instant() }) // site: anonymous
  def plain(pool: java.util.concurrent.Executor, counts: Seq[Int]): Unit = pool.execute(() => counts.sum) // a pure task: nothing to charge
  def asynchronous(clock: Clock): java.util.concurrent.CompletableFuture[Instant] =
    java.util.concurrent.CompletableFuture.supplyAsync(() => clock.instant()) // site: async
}

/** A run handed to a `tools.PeriodicLoop` is a task of the scheduler it arms, though it is a function value, not a Runnable. */
object Looped {
  def armed(clock: Clock, scheduler: java.util.concurrent.ScheduledExecutorService): Unit =
    tools.PeriodicLoop.repeating("looped", () => { clock.instant(); tools.TickRun.Completed }, scala.concurrent.duration.Duration(1, "s"), // site: looped
      scala.concurrent.duration.Duration(1, "s"), tools.TickRecorder.Unrecorded, play.api.Logger("looped"), scheduler).start()
}

/** Arming a task reaches the task's reads, which run later and are a unit of work of their own. */
object Arming {
  def arm(pool: java.util.concurrent.Executor, clock: Clock): Unit = Handed.executed(pool, clock) // site: arming
}

/** A constructor runs in its own class and its super constructors, never in a sibling's: the parent's subtypes' are no targets. */
open class Forwarding
final class ClockedChild(clock: Clock) extends Forwarding { val born: Instant = clock.instant() } // site: sibling constructor
final class PureChild extends Forwarding { val size: Int = 1 }

/** A call dispatches to the receiver's static type and its overrides, never to an ancestor the type overrides. */
trait ClockedBase { def reading(clock: Clock): Instant = clock.instant() } // site: overridden base
class PureMid extends ClockedBase { override def reading(clock: Clock): Instant = Instant.EPOCH }
object Dispatching { def viaMid(mid: PureMid, clock: Clock): Instant = mid.reading(clock) }

/** What a call reads as receiver and arguments (ClassReferences.Operands): a local, a field, a computed value. */
final class Probing(root: Path) {
  def sameLocal(path: Path): Boolean =
    Files.isDirectory(path) // site: operand local
    || Files.isDirectory(path) // site: operand local again
  def twoLocals(path: Path, file: Path): Boolean =
    Files.isDirectory(path) // site: operand first of two
    || Files.isDirectory(file) // site: operand second of two
  def fieldAndLocal(path: Path): Boolean =
    Files.isDirectory(root) // site: operand field
    || Files.isDirectory(path) // site: operand beside field
  def computed(path: Path): Boolean = Files.isDirectory(path.resolve("a")) // site: operand computed
  /** A local captured by lambdas: the compiler renames the copies (`path$1`, `path$2`), one source local. */
  def capturedTwice(path: Path): Seq[Boolean] =
    Seq(1).map(_ => Files.isDirectory(path)) // site: operand captured first
      ++ Seq(2).map(_ => Files.isDirectory(path)) // site: operand captured second
  def capturedTwo(path: Path, file: Path): Seq[Boolean] =
    Seq(1).map(_ => Files.isDirectory(path)) // site: operand captured path
      ++ Seq(2).map(_ => Files.isDirectory(file)) // site: operand captured file
}

/** A lazy val that only BUILDS a lambda it hands to a production class runs none: reading the val is no site, though the
 *  lambda's own line is one. A lazy val that RUNS its lambda (a library combinator) is read as an effect. */
final class Kept(val ask: Instant => Unit)
final class Lazily(clock: Clock) {
  lazy val built: Kept = new Kept(_ => clock.instant()) // site: lazy built
  lazy val ran: Seq[Instant] = Seq(1).map(_ => clock.instant()) // site: lazy ran
  def useBuilt(): Kept = built
  def useRan(): Seq[Instant] = ran // site: lazy ran read
}

/** A collaborator that does IO in one method and computes in another: a call of the pure one is no site (only the
 *  called method's own reach is charged, never the class's). */
final class FileScraping(path: Path) {
  def fetch(): Boolean = Files.exists(path) // site: collaborator's own IO
  def reduce(parts: Seq[Int]): Int = if (parts.isEmpty) 0 else parts.sum
}
object Reducing {
  def reduced(scraping: FileScraping, parts: Seq[Int]): Int = if (parts.size > 1) scraping.reduce(parts) else 0
}

/** The same in a trait (a wiring mixin): the trait holds the lazy val's body, the class the once-only machinery. */
trait LazilyMixed {
  def clock: Clock
  lazy val mixed: Kept = new Kept(_ => clock.instant()) // site: trait lazy built
  def useMixed(): Kept = mixed
}
final class LazilyWired(val clock: Clock) extends LazilyMixed
