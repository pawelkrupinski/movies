package tools.constructionfixture

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant}
import java.util.concurrent.{ExecutorService, Executors}

// MixedEffectsSpec's construction fixture: the shapes the Scala `construction-io` measure tells apart (CLAUDE.md, "No IO
// at construction"), read from their class files. Each site reached while an object or class is built is marked
// with a `built:` marker comment on its line; a type that must have none says so in its doc.

/** A class body's val reads the clock. */
final class ClockAtBirth(clock: Clock) { val born: Instant = clock.instant() } // built: class val

/** An object's body reads a file: it runs at the object's first touch. */
object FilesAtLoad { val rooted: Boolean = Files.exists(java.nio.file.Paths.get("/")) } // built: object val

/** The class body calls a private method that reads a file. */
final class LoadsInBody(path: Path) {
  private def load(): Int = Files.readAllLines(path).size
  val lines: Int = load() // built: through a method
}

/** A lazy val forced by the body is read at construction. */
final class ForcesLazy(path: Path) {
  lazy val size: Long = Files.size(path)
  val eager: Long = size // built: forced lazy
}

/** A lambda a library combinator runs at once is the body's own. */
final class MapsAtBirth(paths: Seq[Path]) {
  val sizes: Seq[Long] = paths.map(p => Files.size(p)) // built: combinator lambda
}

/** A thread pool started by the body. */
final class PoolAtBirth { val pool: ExecutorService = Executors.newSingleThreadExecutor() } // built: pool

/** A warning logged by an object's body (an info line, or making the logger, is none). */
object WarnsAtLoad {
  private val log = org.slf4j.LoggerFactory.getLogger("warns")
  log.info("loading")
  log.warn("loaded") // built: warn log
}

/** Building another class that reads the world at birth reads it too. */
final class BuildsClocked(clock: Clock) { val child: ClockAtBirth = new ClockAtBirth(clock) } // built: built class

/** A trait's body runs in every class mixing it in: charged to the trait, once. */
trait StampedAtMix {
  def clock: Clock
  val mixedAt: Instant = clock.instant() // built: trait body
}
/** None of its own: the trait's body is the trait's. */
final class MixesStamped(val clock: Clock) extends StampedAtMix

/** A parent's body is the parent's, never again its child's. */
abstract class ExistsAtBirth(path: Path) { val exists: Boolean = Files.exists(path) } // built: parent body
/** None of its own. */
final class ExistsChild(path: Path) extends ExistsAtBirth(path)

/** None: a lazy val the body never forces. */
final class LazyOnly(path: Path) {
  lazy val size: Long = Files.size(path)
  def get: Long = size
}

/** None: a lambda kept in a field runs when called, not at construction -- in a class, an object, or a class another body builds. */
final class KeepsReader(path: Path) { val read: () => Long = () => Files.size(path) }
object KeepsSleeper { val sleep: Long => Unit = millis => Thread.sleep(millis) }
final class BuildsKeeper(path: Path) { val keeper: KeepsReader = new KeepsReader(path) }

/** None: a method reads, the body does not. */
final class ReadsOnCall(path: Path) { def size: Long = Files.size(path) }

/** None: a by-name argument handed to a production constructor is evaluated by the built object, later. */
final class Later(today: => Instant) { def at: Instant = today }
final class BuildsLater(clock: Clock) { val later: Later = new Later(clock.instant()) }

/** None: an anonymous class built by a method is that method's doing, at its call. */
object MakesAnonymous {
  def make(clock: Clock): Runnable = new Runnable { private val at: Instant = clock.instant(); def run(): Unit = at.getNano: Unit }
}

/** None: an adapter -- a port's implementation doing IO itself -- may build its own resource at construction, and building
 *  one is no IO of its builder's; calling its method from a body is. */
trait Sizes { def size(): Long }
final class FileSizes(path: Path) extends Sizes {
  private val first: Long = Files.size(path)
  def size(): Long = Files.size(path) + first * 0
}
final class BuildsSizes(path: Path) { val sizes: Sizes = new FileSizes(path) }
final class AsksSizes(sizes: Sizes) { val first: Long = sizes.size() } // built: adapter's method

/** None: a lambda handed to a production constructor is kept by it, whatever its arity. */
final class Pairing(each: (Path, Int) => Unit) { def deliver(p: Path): Unit = each(p, 1) }
final class BuildsPairing(path: Path) {
  def pairing(): Pairing = new Pairing((p, n) => { Files.size(p) + n; () })
  val built: Pairing = pairing()
  val at: Path = path
}
/** None: a lambda run at once (a combinator's) that only builds an object keeping its own lambda. */
final class PairsAtBirth(sizes: Seq[Int]) { val pairings: Seq[Pairing] = sizes.map(n => new Pairing((p, k) => { Files.size(p) + n + k; () })) }

/** None: a callback of another interface a library keeps (a task built, not run), and a lambda a method returns. */
final class TaskAtBirth(path: Path) { val task: java.util.concurrent.FutureTask[Long] = new java.util.concurrent.FutureTask[Long](() => Files.size(path)) }
final class ReturnsReader(path: Path) {
  def reader(p: Path): () => Long = () => Files.size(p)
  val read: () => Long = reader(path)
}
