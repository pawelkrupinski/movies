package tools.measurefixture

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant}
import java.util.concurrent.{Executor, ScheduledExecutorService}

import scala.concurrent.duration.Duration

// THE MEASURES' NEGATIVE FIXTURES (CLAUDE.md, "Code quality ratchets"): one PAIR a false positive a Scala measure once
// counted -- the shape that must NOT count, and its positive twin that still must. Each method's def line says which:
// `// must count: <kind>` or `// must not count: <kind>` (`mixed`, `clock-reads`, `repeat-reads`). Held end to end:
// MeasureFixturesSpec (common) reads these class files' effect sites (project/MixedEffects.scala) and holds them to
// test/resources/measure-fixtures/effect-sites.tsv; quality's MeasureFixturesSpec runs the rows' measures
// (quality.MixedMethods) over this source and those sites and holds every marker. A future false positive is fixed by
// adding its pair here first, failing, then the measure's fix.

/** 8992401419: a one-case unguarded irrefutable partial function destructures; it decides nothing. */
final class Destructuring(root: Path) {
  def destructured(pairs: Seq[(String, Int)]): Int = { // must not count: mixed
    val there = Files.exists(root)
    pairs.map { case (name, size) => name.length + size }.sum + (if (there) 1 else 0)
  }
  def refuted(pairs: Seq[(String, Int)]): Int = { // must count: mixed
    val there = Files.exists(root)
    pairs.collect { case (name, 0) => name.length }.sum + (if (there) 1 else 0)
  }
}

/** 42b2a75ba6: a method that only ARMS a task reaching IO holds no effect: the task's body is, charged at its lambda. */
object Arming {
  def handOver(pool: Executor, clock: Clock): Unit = pool.execute(() => clock.instant())
  def at(clock: Clock): Instant = clock.instant()
  def armed(pool: Executor, clock: Clock, counts: Seq[Int]): Int = { // must not count: mixed
    handOver(pool, clock)
    if (counts.isEmpty) 0 else if (counts.size > 1) counts.sum else counts.head
  }
  def called(clock: Clock, counts: Seq[Int]): Int = { // must count: mixed
    at(clock)
    if (counts.isEmpty) 0 else if (counts.size > 1) counts.sum else counts.head
  }
}

/** 743a29da7f: a run handed to a `tools.PeriodicLoop` is a task of its own, never part of the chain that arms it; a lambda
 *  run at once is the method's own. */
object Ticking {
  def armed(clock: Clock, scheduler: ScheduledExecutorService): Instant = { // must not count: clock-reads
    tools.PeriodicLoop.repeating("ticking", () => { clock.instant(); tools.TickRun.Completed }, Duration(1, "s"),
      Duration(1, "s"), tools.TickRecorder.Unrecorded, play.api.Logger("ticking"), scheduler).start()
    clock.instant()
  }
  def inline(clock: Clock): Instant = { // must count: clock-reads
    Seq(1).foreach(_ => clock.instant())
    clock.instant()
  }
}

/** 1444b5ead1: a wrapper named like a read (`reading`) that only marks `blocking` is no read: two distinct reads through it
 *  are no repeat, one read made twice through it still is. */
final class Waiting(root: Path) {
  private def reading[T](body: => T): T = scala.concurrent.blocking(body)
  def distinct(first: Path, second: Path): Boolean = { // must not count: repeat-reads
    val a = reading(Files.exists(first))
    val b = reading(Files.isDirectory(second))
    a && b
  }
  // (a field: a parameter captured by two thunks reads as two locals, `path$1` and `path$2`, which tell the reads apart)
  def repeated(): Boolean = { // must count: repeat-reads
    val a = reading(Files.exists(root))
    val b = reading(Files.exists(root))
    a && b
  }
}

/** 657a976252: an adapter's own per-operation stamp (it does other IO too) is no read of its caller's chain; a clock port's is. */
trait Journal { def append(): Instant }
final class FileJournal(clock: Clock, path: Path) extends Journal {
  def append(): Instant = if (Files.exists(path)) clock.instant() else Instant.EPOCH
}
trait Stamps { def now(): Instant }
final class ClockStamps(clock: Clock) extends Stamps {
  def now(): Instant = clock.instant()
}
final class Stamping(journal: Journal, stamps: Stamps, clock: Clock) {
  def appended(): Instant = { // must not count: clock-reads
    journal.append()
    clock.instant()
  }
  def stamped(): Instant = { // must count: clock-reads
    stamps.now()
    clock.instant()
  }
}

/** 2026-12-09, the safety measures (quality.Safety): a narrow catch is a policy, a catch-all dropping the error is a swallow;
 *  a map's `get` handed on as a function is a lookup, an Option's `.get` a partial call; a `using` Boolean is context, an
 *  explicit one a switch; six parameters are the limit, seven past it. */
object Safe {
  def narrow(text: String): Option[Int] = try Some(text.toInt) catch { case _: NumberFormatException => None } // must not count: swallowed-error
  def dropped(text: String): Option[Int] = scala.util.Try(text.toInt).toOption // must count: swallowed-error
  def lookedUp(byId: Map[Int, String], ids: Seq[Int]): Seq[String] = ids.flatMap(byId.get) // must not count: partial-call
  def forced(value: Option[String]): String = value.get // must count: partial-call
  def contextual(n: Int)(using strict: Boolean): Int = if (strict) n else 0 // must not count: boolean-parameter
  def switched(n: Int, strict: Boolean): Int = if (strict) n else 0 // must count: boolean-parameter
  def six(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int): Int = a + b + c + d + e + f // must not count: parameters
  def seven(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int): Int = a + b + c + d + e + f + g // must count: parameters
}

/** 2026-12-09, the string ids (quality.TypedIds): a name ending in lower-case `id` (`uuid`, `paid`) names no entity's id, and
 *  an `override`'s signature is its supertype's; a `filmId` declared a bare String is one. */
object StringIds {
  def hashed(uuid: String, paid: Long): String = uuid + paid // must not count: string-id
  def stringly(filmId: String, cinemaIds: Seq[String]): String = filmId + cinemaIds.size // must count: string-id
}

/** The construction measure's pair (CLAUDE.md, "No IO at construction"): a lazy val is read when it is forced -- a body
 *  that never forces it builds nothing; a body forcing it reads at construction. Its marker ends the class line. */
final class SizedLater(root: Path) { // must not count: construction-io
  lazy val size: Long = Files.size(root)
  def sized(): Long = size
}
final class SizedNow(root: Path) { // must count: construction-io
  lazy val size: Long = Files.size(root)
  val eager: Long = size
}

/** 2026-12-09, the parameters rule (quality.Safety, the owner): a case-class record's fields are data, held by the data-bag
 *  rule; a class constructor's parameters are a signature. */
object Records {
  /** 2026-12-10 (the owner): a constructor of nothing but collaborators is the class's collaborator list, held by the fan-out limit. */
  final class EightCollaborators(a: java.time.Clock, b: Sink, c: Sink, d: java.util.concurrent.ExecutorService, // must not count: parameters
                                 e: Option[Sink], f: java.time.Clock, g: Sink, h: java.util.concurrent.ExecutorService) {
    def all: Seq[Any] = Seq(a, b, c, d, e, f, g, h)
  }
  final class SevenWithName(label: String, sinks: Seq[Sink], one: Sink, two: Sink, three: Sink, four: Sink, five: Sink) { // must count: parameters
    def names: String = label + sinks.size + Seq(one, two, three, four, five).size
  }
  opaque type Knob = Int // a settings value: the primitive it is, data
  final class SevenWithKnob(clock: java.time.Clock, knob: Knob, s1: Sink, s2: Sink, s3: Sink, s4: Sink, s5: Sink) { // must count: parameters
    def wired: Seq[Any] = Seq(clock, knob, s1, s2, s3, s4, s5)
  }
  trait Sink
  final case class EightFields(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int) // must not count: parameters
  final class EightParameters(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int) { // must count: parameters
    def sum: Int = a + b + c + d + e + f + g + h
  }
}

/** 2026-12-13, the hand-parsed JSON (quality.HandJson; the owner: "I want all json to be mapped to classes and then used"): a
 *  `Reads` is the mapping -- a macro's, a `(__ \ "a")` path's, a lenient scalar's node match inside one -- and a parse decoded
 *  at once into a class is its use; a lookup on a value, a node match outside a `Reads` and a parse kept as a JsValue read
 *  JSON by hand. */
object HandParsedJson {
  import play.api.libs.json.{__, JsObject, JsString, JsNumber, JsValue, Json, Reads}
  final case class Pair(a: Int, b: Option[String])
  def macroReads: Reads[Pair] = Json.reads[Pair] // must not count: hand-json
  def pathReads: Reads[Int] = (__ \ "a").read[Int] // must not count: hand-json
  def lenient: Reads[Int] = Reads { // must not count: hand-json
    case JsString(s) => s.toIntOption.fold[play.api.libs.json.JsResult[Int]](play.api.libs.json.JsError("not a number"))(play.api.libs.json.JsSuccess(_))
    case JsNumber(n) => play.api.libs.json.JsSuccess(n.toInt)
    case _           => play.api.libs.json.JsError("not a number")
  }
  def decoded(text: String): Pair = Json.parse(text).as[Pair](using macroReads) // must not count: hand-json
  def lookedUp(js: JsValue): Int = (js \ "a").as[Int] // must count: hand-json
  def matched(js: JsValue): Int = js match { // must count: hand-json
    case JsObject(fields) => fields.size
    case _                => 0
  }
  def kept(text: String): Int = Json.parse(text).as[JsObject].fields.size // must count: hand-json
}

/** 2026-12-13, the list idioms (quality.ListIdioms; the owner: "don't use List.empty, use Nil ... don't append to List"): a
 *  Vector grows at its end and its `empty` is no List's; a List literal appended to, and `List.empty`, count. */
object Lists {
  def grown(xs: Vector[Int]): Vector[Int] = xs :+ 2 // must not count: list-append
  def appended(): List[Int] = List(1) :+ 2 // must count: list-append
  def nothing(): Vector[Int] = Vector.empty // must not count: list-empty
  def emptied(): List[Int] = List.empty // must count: list-empty
}

/** 2026-12-17, the value-class lambdas (quality.ValueClassLambdas; adopted on the owner's "adopt from bitcashier"): a lambda
 *  over a value class that only unwraps it into a function value is eta-reduced and throws ClassCastException; the same
 *  call through a pattern is not reduced and runs, and an opaque type's `.value` (the `val`'s declared type says it is one)
 *  is no value class. */
final case class FixtureWeight(value: String) extends AnyVal
opaque type FixtureCode = String
object FixtureCode { extension (code: FixtureCode) def value: String = code }
object ValueClassLambda {
  def opaqueByItsVal(f: String => Int): FixtureCode => Int = { val g: FixtureCode => Int = c => f(c.value); g } // must not count: value-class-lambda
  def patterned(ws: List[FixtureWeight], f: String => Int): List[Int] = ws.map { case FixtureWeight(v) => f(v) } // must not count: value-class-lambda
  def unwrapped(ws: List[FixtureWeight], f: String => Int): List[Int] = ws.map(w => f(w.value)) // must count: value-class-lambda
}

/** 2026-12-14, the ports' decorators (quality.PortDecorators; the owner: "add a rule that would do the HttpFetch refactoring
 *  generically in the future"): a wrapper over the forwarding base forwards every member, a decorator is named for its
 *  concern, and a client handed its transport builds none; a wrapper over the bare trait, a client subclassing the port and
 *  a transport built by hand count. */
object PortLinks {
  import tools.{ForwardingHttpFetch, GetOnlyHttpFetch, HttpFetch}
  def forwarded(inner: HttpFetch): HttpFetch = new ForwardingHttpFetch { // must not count: port-bare-impl
    protected def around[T](url: String)(call: HttpFetch => T): T = call(inner)
    protected def next(url: String): HttpFetch = inner
  }
  def bare(): HttpFetch = new HttpFetch { // must count: port-bare-impl
    def get(url: String): String = url
    def post(url: String, body: String, contentType: String): String = body
  }
  def decorated(inner: HttpFetch): HttpFetch = { // must not count: port-subclass-client
    final class TracingHttpFetch extends ForwardingHttpFetch {
      protected def around[T](url: String)(call: HttpFetch => T): T = call(next(url))
      protected def next(url: String): HttpFetch = inner
    }
    new TracingHttpFetch
  }
  def subclassed(inner: HttpFetch): HttpFetch = { // must count: port-subclass-client
    final class TracingClient extends GetOnlyHttpFetch { def get(url: String): String = inner.get(url) }
    new TracingClient
  }
  def injected(client: java.net.http.HttpClient): java.net.http.HttpClient = client // must not count: private-transport
  def built(): java.net.http.HttpClient = java.net.http.HttpClient.newHttpClient() // must count: private-transport
}

/** 2026-12-14, the repeated concepts of a family of implementations (quality.Families: CLAUDE.md, "A family of implementations
 *  is reviewed as one"): two members sharing an accessor's name, or a name alone over different bodies, hold no concept; one
 *  predicate written into two members is one. */
object FamilyConcepts {
  trait Classifier { def accept(code: Int): Boolean }
  final class Strict extends Classifier {
    def accept(code: Int): Boolean = !overloaded(code) && weight(code) > 0
    def label: String = "strict" // must not count: family-concepts
    def overloaded(code: Int): Boolean = code == 429 || code == 503 || code == 502 || (code >= 520 && code <= 530) // must count: family-concepts
    def weight(code: Int): Int = Seq(code / 100, code % 100, code % 10).map(_ * 2).sum // must not count: family-concepts
  }
  final class Lenient extends Classifier {
    def accept(code: Int): Boolean = overloaded(code) || weight(code) < 3
    def label: String = "lenient" // must not count: family-concepts
    def overloaded(code: Int): Boolean = code == 429 || code == 503 || code == 502 || (code >= 520 && code <= 531) // must count: family-concepts
    def weight(code: Int): Int = if (code > 499) code.toString.length else List(code).headOption.getOrElse(1) // must not count: family-concepts
  }
}

/** 2026-12-15: cognitive complexity skips the same irrefutable one-case partial function the mixed measure does: no increment,
 *  no nesting. `cognitive` marks a method past the limit (10): the destructuring one totals 10 (for 1, if 2, if 3, if 4), its
 *  refutable twin 15 (while 1, if 2, if 3, if 4, and the partial function's own 1 + 4 nesting). */
object CognitiveDestructuring {
  def destructured(xs: Seq[Int], pairs: Seq[(String, Int)]): Int = { // must not count: cognitive
    var total = 0
    for (x <- xs) if (x > 0) { if (x > 1) { if (x > 2) total += pairs.map { case (name, size) => name.length + size }.sum } }
    total
  }
  def refuted(counts: Seq[Int], pairs: Seq[(String, Int)]): Int = { // must count: cognitive
    var found = 0
    var at = 0
    while (at < counts.size) {
      if (counts(at) > 0) { if (counts(at) > 1) { if (counts(at) > 2) found += pairs.collect { case (name, 0) => name.length }.sum } }
      at += 1
    }
    found
  }
}

/** 2026-12-17 (the owner, "2B"): a `for ... yield` over an effect sequences it and decides nothing; a `for` over a
 *  collection is a loop. Both hold a `for` and an `if` beside IO: 3 decisions before, the sequencing one 2 now. */
final class Sequencing(root: Path) {
  def sequenced(name: String): Option[Int] = // must not count: mixed
    for { there <- Option(Files.exists(root)); size <- Option(name.length) } yield if (there) size else 0
  def looped(names: Seq[String]): Seq[Int] = // must count: mixed
    for { name <- names; size <- Option(name.length) } yield if (Files.exists(root)) size else 0
}

/** 2026-12-17 (the owner, "2B"): a two-arm match is one decision, as the if/else it is; three arms count as before. */
final class TwoArms(root: Path) {
  def twoArms(found: Option[Int]): Int = { // must not count: mixed
    val there = Files.exists(root)
    found match { case Some(n) => n; case None => there.hashCode }
  }
  def threeArms(found: Int): Int = { // must count: mixed
    val there = Files.exists(root)
    found match { case 1 => 1; case 2 => 4; case _ => there.hashCode }
  }
}

/** 2026-12-20 (ClaimedEnqueueReaper.start): a method applying one thunk its constructor was handed evaluates that thunk only, the
 *  one its field holds (`every`, a `=> Duration`), never the `() => Instant` handed beside it, which it keeps for another method. */
final class Kept(read: () => Instant, every: => java.time.Duration) {
  def armed(clock: Clock): Instant = { // must not count: clock-reads
    every.getSeconds
    clock.instant()
  }
  def ran(clock: Clock): Instant = { // must count: clock-reads
    read()
    clock.instant()
  }
}
object Keeping {
  def kept(clock: Clock): Kept = new Kept(() => clock.instant(), java.time.Duration.ofSeconds(1))
}

/** 2026-12-20 (CaffeineMovieCache.start): a callback handed to the change feed runs per change, on the stream's thread: a unit of
 *  its own, as a task is (its body behind the `$anonfun$adapted$` bridge too); a function handed to a method that runs it at once
 *  is the caller's. */
object Watching {
  def watched(feed: services.movies.MovieChangeFeed, clock: Clock): Instant = { // must not count: clock-reads
    feed.watchChangesFenced((_, _) => { clock.instant(); () }, _ => ()) // a (film, Long) callback: built as a boxing bridge
    clock.instant()
  }
  def each(rows: Seq[Int])(visit: Int => Unit): Unit = rows.foreach(visit)
  def visited(rows: Seq[Int], clock: Clock): Instant = { // must count: clock-reads
    each(rows)(_ => { clock.instant(); () })
    clock.instant()
  }
}

/** 2026-12-20 (ClaimedEnqueueReaper.scheduleNext): a clock read marked `// reread: <why>` is a deliberate second read, as a
 *  marked repeat read is; the same read unmarked still counts. */
object Rereading {
  def marked(clock: Clock): Long = { // must not count: clock-reads
    val started = clock.millis()
    clock.millis() - started // reread: the run took time; its end is read after it
  }
  def unmarked(clock: Clock): Long = { // must count: clock-reads
    val started = clock.millis()
    clock.millis() - started
  }
}

/** 2026-12-20 (PeriodicLoop.start): a match on a constructor val typed by the source's own data enum dispatches on a decision its
 *  builder made, as a match on a parameter of our types does; on a field of a library enum it decides. */
enum FixturePace { case Fast, Slow, Paused }
final class Paced(pace: FixturePace, unit: java.util.concurrent.TimeUnit, root: Path) {
  def started(): Boolean = pace match { // must not count: mixed
    case FixturePace.Fast   => Files.exists(root)
    case FixturePace.Slow   => Files.isDirectory(root)
    case FixturePace.Paused => Files.isReadable(root)
  }
  def timed(): Boolean = unit match { // must count: mixed
    case java.util.concurrent.TimeUnit.SECONDS => Files.exists(root)
    case java.util.concurrent.TimeUnit.MINUTES => Files.isDirectory(root)
    case _                                     => Files.isReadable(root)
  }
}

/** 2026-12-20 (UkScraperCatalog.scraper): a constructor's lines span the members it initialises after a method, but a lambda that
 *  method builds (`Try`'s by-name, a bare `$anonfun$1`) is the method's code, never the constructor's: building the class reaches
 *  no IO. One the constructor builds itself is its own. */
final class ReadLater(root: Path) {
  def size(): Long = {
    val tried = scala.util.Try(Files.size(root))
    tried.fold(_ => 0L, identity)
  }
  val label: String = root.toString
}
final class ReadNow(root: Path) {
  val size: Long = {
    val tried = scala.util.Try(Files.size(root))
    tried.fold(_ => 0L, identity)
  }
}
object Built {
  def later(kind: Int, root: Path): AnyRef = kind match { // must not count: mixed
    case 0 => new ReadLater(root)
    case 1 => new ReadLater(root.getParent)
    case _ => root
  }
  def now(kind: Int, root: Path): AnyRef = kind match { // must count: mixed
    case 0 => new ReadNow(root)
    case 1 => new ReadNow(root.getParent)
    case _ => root
  }
}
