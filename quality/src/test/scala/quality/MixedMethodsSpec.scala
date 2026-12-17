package quality

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ThePoint.thePoint

/** The Scala `mixed` rows: a method holding an effect site (`sbt effectSites`' lines) whose cyclomatic complexity
 *  reaches the design rules' limit is one; the split shape -- a pure decision and a thin orchestrator -- is none, nor is
 *  a composition root's `main`. */
class MixedMethodsSpec extends AnyFlatSpec with Matchers {

  private val path = "worker/src/main/scala/a/Refresher.scala"
  private val source =
    """package a
      |
      |final class MixedRefresher(stamps: Stamps) {
      |  def refresh(counts: Seq[Int]): Int = {
      |    val at = stamps.now()
      |    if (counts.isEmpty) 0 else if (at > 10) counts.sum else counts.size
      |  }
      |  def each(counts: Seq[Int]): Seq[Int] =
      |    counts.map { c =>
      |      if (c > 0 && stamps.now() > 10) c else if (c < -5) -c else 0
      |    }
      |}
      |
      |object Refresh {
      |  def decide(counts: Seq[Int], at: Long): Int = if (counts.isEmpty) 0 else if (at > 10) counts.sum else counts.size
      |}
      |final class SplitRefresher(stamps: Stamps) {
      |  def refresh(counts: Seq[Int]): Int = Refresh.decide(counts, stamps.now())
      |}
      |
      |object Tool {
      |  def main(args: Array[String]): Unit = {
      |    val at = System.nanoTime
      |    if (args.isEmpty) println("none") else if (at > 0) println(args.head)
      |  }
      |}
      |""".stripMargin

  private def site(line: Int) = MixedMethods.Site(path, line, "a.X#m", "a.Stamps#now -> java.time.Clock#instant")
  /** The effect sites of the source: every `stamps.now()` and the `main`'s clock read. */
  private val sites = Seq(5, 10, 18, 23).map(site)
  private lazy val measured = QualityReport.measure(Seq(QualityReport.SourceFile(path, source)))
  private lazy val mixed = MixedMethods.of(measured, sites, threshold = 3)

  "a mixed row" should "be a method that holds an effect site and decides, its lambda's site its own" in {
    mixed.map(m => m.key -> m.decisions) shouldBe Seq(s"$path:MixedRefresher.each" -> 4, s"$path:MixedRefresher.refresh" -> 3)
    mixed.map(_.site.line) shouldBe Seq(10, 5)
  }

  it should "be none for the split shape (a pure decision, a thin orchestrator) nor for a composition root's main" in {
    mixed.map(_.key).filter(k => k.contains("Refresh.") || k.contains("SplitRefresher") || k.contains("Tool")) shouldBe empty
  }

  it should "need the limit: one decision fewer is no row, and no site no row" in {
    MixedMethods.of(measured, sites, threshold = 4).map(_.key) shouldBe Seq(s"$path:MixedRefresher.each")
    MixedMethods.of(measured, Nil, threshold = 3) shouldBe empty
  }

  it should "be none for a site whose path only runs into a task it arms: the task's body is the effect, charged at its lambda, never twice" in {
    val arming = Seq(site(5).copy(task = "through"), site(10).copy(task = "through"))
    MixedMethods.of(measured, arming, threshold = 3) shouldBe empty
    MixedMethods.of(measured, Seq(site(5).copy(task = "body")), threshold = 3).map(_.key) shouldBe Seq(s"$path:MixedRefresher.refresh")
  }

  "a task handed to an executor" should "make a mixed row only through the IO in its lambda, charged once; a pure task and its hand-over none" in {
    val handed = "worker/src/main/scala/a/Handing.scala"
    val text =
      """package a
        |
        |final class Handing(pool: java.util.concurrent.Executor, stamps: Stamps) {
        |  def pure(xs: Seq[Int]): Unit = if (xs.isEmpty) () else if (xs.size > 1) pool.execute(() => xs.sum) else pool.execute(() => xs.size)
        |  def timed(xs: Seq[Int]): Unit = if (xs.isEmpty) () else if (xs.size > 1) pool.execute(() => stamps.now()) else ()
        |}
        |""".stripMargin
    val measuredHanding = QualityReport.measure(Seq(QualityReport.SourceFile(handed, text)))
    // the effect measure leaves the hand-over's own call (Executor#execute) out: the sites are the lambda's IO alone
    val lambdaIo = MixedMethods.Site(handed, 5, "a.Handing#timed$$anonfun$1", "a.Stamps#now -> java.time.Clock#instant")
    val found = MixedMethods.of(measuredHanding, Seq(lambdaIo), threshold = 3)
    found.map(m => m.key -> m.site) shouldBe Seq(s"$handed:Handing.timed" -> lambdaIo)
  }

  "the rows" should "hold the limit 0 and each mixed method at its cyclomatic complexity" in {
    MixedMethods.rows(mixed) shouldBe Seq("limit\tmixed\t0", s"mixed\t$path:MixedRefresher.each\t4", s"mixed\t$path:MixedRefresher.refresh\t3")
  }

  "the effect sites file and the design rules table" should "be read, a malformed line left out" in {
    MixedMethods.sites(Seq(s"$path\t5\ta.X#m\tjava.time.Clock#instant", "", "garbled")) shouldBe
      Seq(MixedMethods.Site(path, 5, "a.X#m", "java.time.Clock#instant"))
    MixedMethods.threshold(Seq("# x", "limit\tcognitive\t10\tscala", "limit\tmixed-cyclomatic\t3\tscala py js")) shouldBe 3
    an[IllegalStateException] should be thrownBy MixedMethods.threshold(Seq("limit\tcognitive\t10\tscala"))
  }

  "the ranked list" should "rank each module's mixed methods, most complex first, a long path cut to its ends" in {
    MixedMethods.ranked(mixed) shouldBe Seq("module\trank\tmethod\tat\tdecisions\teffect",
      s"worker\t1\t$path:MixedRefresher.each\t$path:8\t4\ta.Stamps#now -> java.time.Clock#instant (line 10)",
      s"worker\t2\t$path:MixedRefresher.refresh\t$path:4\t3\ta.Stamps#now -> java.time.Clock#instant (line 5)")
    MixedMethods.shortened("a -> b -> c -> d") shouldBe "a -> b -> ... -> d"
  }

  "the explanation" should "list a mixed method's sites, its decisions and the dispatch left out of its count, and each chain's reads with their frames" in {
    val refresh = mixed.find(_.key.endsWith("MixedRefresher.refresh")).get
    val chain = MixedMethods.ChainRoot("k", 2, Seq("k" -> site(5), "c" -> site(10)))
    MixedMethods.explained(Seq(refresh), Seq(chain), Nil) shouldBe Seq(
      s"mixed\t${refresh.key}\tsite\t$path:5\ta.Stamps#now -> java.time.Clock#instant\t",
      s"mixed\t${refresh.key}\tdecision\t$path:6\tif", s"mixed\t${refresh.key}\tdecision\t$path:6\tif",
      s"clock-reads\tk\tread\t$path:5\tk\t\ta.Stamps#now -> java.time.Clock#instant\t",
      s"clock-reads\tk\tread\t$path:10\tc\t\ta.Stamps#now -> java.time.Clock#instant\t")
  }

  it should "name each read's frame in a chain: the callee's own read under the callee" in {
    val found = MixedMethods.clockReadChains(QualityReport.measure(Seq(QualityReport.SourceFile(chainPath, chainSource))),
      Seq(read("caller own", "caller"), read("caller calls", "caller", "a.Chains#callee -> java.time.Clock#instant"), read("callee own", "callee")))
    found.map(r => r.key -> r.reads.map { case (frame, s) => frame -> s.line }) shouldBe
      Seq(s"$chainPath:Chains.caller" -> Seq(s"$chainPath:Chains.callee" -> chainLine("callee own"), s"$chainPath:Chains.caller" -> chainLine("caller own")))
  }

  "a double clock read" should "be a method reading the wall clock on two lines, whatever its complexity; a duration's reads none" in {
    val twice = "common/src/main/scala/a/Window.scala"
    val text =
      """package a
        |
        |final class Window(clock: java.time.Clock, stopwatch: Stopwatch) {
        |  def label(): String = {
        |    val today = java.time.LocalDate.now(clock)
        |    s"$today ${java.time.Year.now(clock)}"
        |  }
        |  def once(): String = java.time.LocalDate.now(clock).toString
        |  def timed(): Long = {
        |    val start = stopwatch.nanos()
        |    stopwatch.nanos() - start
        |  }
        |}
        |""".stripMargin
    val reads = Seq(MixedMethods.Site(twice, 5, "a.Window#label", "java.time.LocalDate#now"),
      MixedMethods.Site(twice, 6, "a.Window#label", "a.Years#of -> java.time.Clock#instant"),
      MixedMethods.Site(twice, 8, "a.Window#once", "java.time.LocalDate#now"),
      MixedMethods.Site(twice, 10, "a.Window#timed", "a.Stopwatch#nanos -> java.lang.System#nanoTime"),
      MixedMethods.Site(twice, 11, "a.Window#timed", "a.Stopwatch#nanos -> java.lang.System#nanoTime"))
    val found = MixedMethods.clockReads(QualityReport.measure(Seq(QualityReport.SourceFile(twice, text))), reads)
    found shouldBe Seq(s"$twice:Window.label" -> 2)
    MixedMethods.clockReadRows(found) shouldBe Seq("limit\tclock-reads\t1", s"clock-reads\t$twice:Window.label\t2")
  }

  /** The chain shapes: a source whose lines marked `// <name>` hold the clock reads (a call is one whose path starts at a callee). */
  private val chainPath = "worker/src/main/scala/a/Chains.scala"
  private val chainSource =
    """package a
      |
      |final class Chains(clock: java.time.Clock) {
      |  def caller(): Unit = {
      |    clock.instant() // caller own
      |    callee() // caller calls
      |  }
      |  def callee(): java.time.Instant = clock.instant() // callee own
      |  def single(): Unit = clock.instant() // single own
      |  def top(): Unit = {
      |    clock.instant() // top own
      |    left() // top left
      |    right() // top right
      |  }
      |  def left(): Unit = shared() // left calls
      |  def right(): Unit = shared() // right calls
      |  def shared(): java.time.Instant = clock.instant() // shared own
      |  def tasked(pool: java.util.concurrent.Executor): Unit = {
      |    clock.instant() // tasked own
      |    pool.execute(() => clock.instant()) // tasked task
      |  }
      |  def ping(): Unit = {
      |    clock.instant() // ping own
      |    pong() // ping calls
      |  }
      |  def pong(): Unit = {
      |    clock.instant() // pong own
      |    ping() // pong calls
      |  }
      |}
      |""".stripMargin
  private def chainLine(name: String): Int = chainSource.linesIterator.indexWhere(_.endsWith("// " + name)) + 1
  private def read(name: String, method: String, reaches: String = "java.time.Clock#instant") = MixedMethods.Site(chainPath, chainLine(name), s"a.Chains#$method", reaches)
  private def chains(sites: MixedMethods.Site*): Seq[(String, Int)] =
    MixedMethods.clockReads(QualityReport.measure(Seq(QualityReport.SourceFile(chainPath, chainSource))), sites)
  private def row(method: String, reads: Int) = s"$chainPath:Chains.$method" -> reads

  "a clock read chain" should "be one row at the caller when a caller and its callee read once each, none for the callee or a single read" in {
    chains(read("caller own", "caller"), read("caller calls", "caller", "a.Chains#callee -> java.time.Clock#instant"),
      read("callee own", "callee"), read("single own", "single")) shouldBe Seq(row("caller", 2))
  }

  it should "count a read reached by two paths once (a diamond) and a cycle once, at its least key" in {
    chains(read("top own", "top"), read("top left", "top", "a.Chains#left -> a.Chains#shared -> java.time.Clock#instant"),
      read("top right", "top", "a.Chains#right -> a.Chains#shared -> java.time.Clock#instant"), read("left calls", "left", "a.Chains#shared -> java.time.Clock#instant"),
      read("right calls", "right", "a.Chains#shared -> java.time.Clock#instant"), read("shared own", "shared")) shouldBe Seq(row("top", 2))
    chains(read("ping own", "ping"), read("ping calls", "ping", "a.Chains#pong -> a.Chains#ping -> java.time.Clock#instant"),
      read("pong own", "pong"), read("pong calls", "pong", "a.Chains#ping -> a.Chains#pong -> java.time.Clock#instant")) shouldBe Seq(row("ping", 2))
  }

  it should "count a task handed to an executor as a unit of its own: the arming method's reads and the task's are not one chain" in {
    chains(read("tasked own", "tasked"), read("tasked task", "tasked$$anonfun$1").copy(task = "body")) shouldBe empty
    chains(read("tasked task", "tasked$$anonfun$1")) shouldBe empty
  }

  it should "count a task's own double read, at the method defining it" in {
    chains(read("tasked own", "tasked$$anonfun$1").copy(task = "body"), read("tasked task", "tasked$$anonfun$1").copy(task = "body")) shouldBe Seq(row("tasked#task", 2))
  }

  it should "leave out the reads a call reaches by arming a task: they run later, on the scheduler" in {
    val armed = "a.Chains#arm -> a.Chains#arm$$anonfun$1 -> java.time.Clock#instant"
    chains(read("caller own", "caller"), read("caller calls", "caller", armed).copy(task = "through")) shouldBe empty
    chains(read("caller own", "caller"), read("caller calls", "caller", armed)) shouldBe Seq(row("caller", 2))
  }

  it should "count one read once however many call lines of its callers reach it (a frame without a site of its own is no read)" in {
    val ghost = "a.Chains#ghost -> a.Chains#callee -> java.time.Clock#instant"
    chains(read("callee own", "callee"), read("caller own", "caller", "a.Chains#callee -> java.time.Clock#instant"),
      read("caller calls", "caller", ghost)) shouldBe empty
    chains(read("caller own", "caller"), read("callee own", "callee"), read("caller calls", "caller", ghost)) shouldBe Seq(row("caller", 2))
  }

  it should "leave out an adapter's own stamp (the adapter does other IO too) but count a clock port's" in {
    val stamp = "a.PacedFetch#get -> a.PacedFetch#pace -> java.time.Clock#instant"
    chains(read("caller own", "caller"), read("caller calls", "caller", stamp).copy(entry = "a.PacedFetch#get", stamping = true)) shouldBe empty
    chains(read("caller own", "caller"), read("caller calls", "caller", "a.Ports#now -> java.time.Clock#instant").copy(entry = "a.Ports#now")) shouldBe Seq(row("caller", 2))
  }

  it should "leave out a composition root's main" in {
    MixedMethods.clockReads(measured, Seq(23, 24).map(site)) shouldBe empty
  }

  /** The repeated-read shapes: a source whose lines marked `// <name>` hold the reads of a repository's `find` or `list`. */
  private val repeatPath = "worker/src/main/scala/a/Repeats.scala"
  private val repeatSource =
    """package a
      |
      |final class Repeats(repo: Repo) {
      |  def twice(id: Int): Unit = {
      |    repo.find(id) // twice first
      |    repo.find(id) // twice second
      |  }
      |  def different(id: Int): Unit = {
      |    repo.find(id) // different find
      |    repo.list() // different list
      |  }
      |  def retry(id: Int): Unit = {
      |    repo.find(id) // retry first
      |    repo.find(id) // reread: the compare-and-set lost, so the winner is fetched again
      |  }
      |  def paging(): Unit = {
      |    var page = 0
      |    while (page < 3) { repo.list(); page += 1 } // paging
      |  }
      |  def outer(id: Int): Unit = {
      |    repo.find(id) // outer own
      |    inner(id) // outer calls
      |  }
      |  def inner(id: Int): Unit = repo.find(id) // inner own
      |  def writes(id: Int): Unit = {
      |    repo.update(id) // writes first
      |    repo.update(id) // writes second
      |  }
      |}
      |""".stripMargin
  private def repeatLine(name: String): Int = repeatSource.linesIterator.indexWhere(_.endsWith("// " + name)) + 1
  private def access(name: String, method: String, entry: String, reaches: String = "") =
    MixedMethods.Site(repeatPath, repeatLine(name), s"a.Repeats#$method", if (reaches.isEmpty) s"$entry -> com.mongodb.X#y" else reaches, entry)
  private def repeats(sites: MixedMethods.Site*): Seq[(String, Int)] =
    MixedMethods.repeatReads(QualityReport.measure(Seq(QualityReport.SourceFile(repeatPath, repeatSource))), sites,
      MixedMethods.rereadLines(repeatPath, repeatSource))
  private val find = "a.MongoRepo#find"

  "a repeated read" should "be one row at the root of a chain fetching one source twice; two different reads none" in {
    repeats(access("twice first", "twice", find), access("twice second", "twice", find)) shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
    repeats(access("different find", "different", find), access("different list", "different", "a.MongoRepo#list")) shouldBe empty
  }

  it should "ignore a by-name wrapper's blocking marker: its five wrapped reads are no repeat, a true repeat inside it still is" in {
    val wrapper = "a.Repeats#reading$1"
    val marker = s"$wrapper -> a.Repeats#reading$$1$$$$anonfun$$1 -> scala.concurrent.package$$#blocking"
    repeats(access("twice first", "twice", wrapper, marker), access("twice second", "twice", wrapper, marker)) shouldBe empty
    repeats(access("twice first", "twice", find), access("twice second", "twice", find),
      access("twice first", "twice", wrapper, marker), access("twice second", "twice", wrapper, marker)) shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
  }

  it should "ignore a wait on a future: `Await.result` behind a helper named like a read is no read of a source" in {
    val waiting = "a.Repeats#read$2"
    val path = s"$waiting -> scala.concurrent.Await$$#result"
    repeats(access("twice first", "twice", waiting, path), access("twice second", "twice", waiting, path)) shouldBe empty
  }

  /** The `twice` shapes' two reads of one entry, each reading `first` / `second` as its operands (`?`: not resolved). */
  private def twiceReading(first: String, second: String) =
    repeats(access("twice first", "twice", find).copy(operands = first), access("twice second", "twice", find).copy(operands = second))

  it should "count two reads of one entry only when their operands are not told apart: the same local a row, other locals none" in {
    twiceReading("L:id", "L:id") shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
    twiceReading("L:path", "L:file") shouldBe empty
    twiceReading("S:a.B.root,\"x", "S:a.B.root,\"y") shouldBe empty
    twiceReading("L:a,L:b", "L:a,L:b") shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
  }

  it should "tell a field from a local, and keep an operand the bytecode does not resolve as a repeat" in {
    twiceReading("L:this.root", "L:path") shouldBe empty
    twiceReading("?", "L:path") shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
    twiceReading("", "L:path") shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
    twiceReading("L:path,?", "L:path,?") shouldBe Seq(s"$repeatPath:Repeats.twice" -> 2)
  }

  it should "tell locals apart only inside one source method: a callee takes the caller's value under another name" in {
    val chain = Seq(access("outer own", "outer", find).copy(operands = "L:id"),
      access("outer calls", "outer", find, s"a.Repeats#inner -> $find -> com.mongodb.X#y"),
      access("inner own", "inner", find).copy(operands = "L:key"))
    repeats(chain*) shouldBe Seq(s"$repeatPath:Repeats.outer" -> 2)
  }

  it should "reach through a callee: one row at the caller, none for the callee" in {
    repeats(access("outer own", "outer", find), access("outer calls", "outer", find, s"a.Repeats#inner -> $find -> com.mongodb.X#y"),
      access("inner own", "inner", find)) shouldBe Seq(s"$repeatPath:Repeats.outer" -> 2)
  }

  it should "leave out a line marked `// reread: <why>` (a compare-and-set retry), a paging loop's one line and writes" in {
    repeats(access("retry first", "retry", find), access("retry second", "retry", find)) shouldBe empty
    repeats(access("paging", "paging", "a.MongoRepo#list")) shouldBe empty
    repeats(access("writes first", "writes", "a.MongoRepo#update"), access("writes second", "writes", "a.MongoRepo#update")) shouldBe empty
    MixedMethods.repeatReadRows(Seq("k" -> 2)) shouldBe Seq("limit\trepeat-reads\t1", "repeat-reads\tk\t2")
  }

  it should "not count two stamping writes of an adapter as a repeated fetch" in {
    repeats(access("writes first", "writes", "a.MongoRepo#touch").copy(stamping = true), access("writes second", "writes", "a.MongoRepo#touch").copy(stamping = true)) shouldBe empty
  }

  it should "be read from the sites file's fifth column, and leave the clock to clock-reads" in {
    MixedMethods.sites(Seq(s"$repeatPath\t5\ta.X#m\ta.R#find -> java.nio.file.Files#readAllBytes\ta.R#find")) shouldBe
      Seq(MixedMethods.Site(repeatPath, 5, "a.X#m", "a.R#find -> java.nio.file.Files#readAllBytes", "a.R#find"))
    MixedMethods.sites(Seq(s"$repeatPath\t5\ta.X#m\ta.R#find -> java.nio.file.Files#readAllBytes\ta.R#find\t\t\tL:id,S:a.B.c")).map(_.operands) shouldBe Seq("L:id,S:a.B.c")
    MixedMethods.readsSource(MixedMethods.Site(repeatPath, 5, "m", "a.Clocks#now -> java.time.Clock#instant", "a.Clocks#now")) shouldBe false
    MixedMethods.readsSource(MixedMethods.Site(repeatPath, 5, "m", "java.lang.System#getenv", "java.lang.System#getenv")) shouldBe true
  }

  /** The dispatch shapes: a source whose lines marked `// <name>` hold the sites. */
  private val dispatchPath = "worker/src/main/scala/a/Dispatcher.scala"
  private val dispatchSource =
    """package a
      |
      |final class Dispatcher(repo: Repo, stamps: Stamps) {
      |  def thin(id: Int): Unit =
      |    Refresh.decide(repo.find(id), stamps.now()) match { // decide
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  def throughVal(id: Int): Unit = {
      |    val outcome = Refresh.decide(repo.find(id), stamps.now()) // val
      |    outcome match {
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  }
      |  def furtherDecision(id: Int): Unit =
      |    Refresh.decide(repo.find(id), stamps.now()) match { // further
      |      case Unchanged => ()
      |      case Touched(at) => if (at > 5) repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  def onEffect(id: Int): Unit =
      |    repo.find(id) match { // effect
      |      case Some(1) => repo.touch(id, 1)
      |      case Some(at) => repo.touch(id, at)
      |      case None => ()
      |    }
      |  def onCallOfEffect(id: Int): Unit =
      |    repo.find(id).map(_ + 1) match { // call
      |      case Some(1) => repo.touch(id, 1)
      |      case Some(at) => repo.touch(id, at)
      |      case None => ()
      |    }
      |  def guarded(id: Int): Unit =
      |    Refresh.decide(repo.find(id), stamps.now()) match { // guarded
      |      case Unchanged => ()
      |      case Touched(at) if at > 5 => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  def parameter(id: Int, outcome: Outcome): Unit =
      |    outcome match {
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at) // parameter
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  def libraryParameter(id: Int, found: Option[Int]): Unit =
      |    found match {
      |      case Some(1) => repo.touch(id, 1) // library
      |      case Some(at) => repo.touch(id, at)
      |      case None => ()
      |    }
      |  def beside(id: Int): Unit = {
      |    if (id < 0) repo.touch(id, 0) // beside
      |    Refresh.decide(repo.find(id), stamps.now()) match {
      |      case Unchanged => logger.info(s"unchanged: ${(id * 100).round}%")
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, Rating.of(rating), at)
      |    }
      |  }
      |  def inline(id: Int): Unit = {
      |    if (id < 0 && id > -9) repo.touch(id, 0) // inline
      |    Refresh.decide(repo.find(id), stamps.now()) match {
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  }
      |  def fatArm(id: Int): Unit = {
      |    if (id < 0) repo.touch(id, 0)
      |    Refresh.decide(repo.find(id), stamps.now()) match {
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => { repo.touch(id, at); repo.update(id, rating, at) } // fat
      |    }
      |  }
      |  def computedArm(id: Int): Unit = {
      |    if (id < 0) repo.touch(id, 0)
      |    Refresh.decide(repo.find(id), stamps.now()) match {
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at + 1) // computed
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  }
      |  def interleaved(id: Int): Unit = {
      |    if (id < 0) repo.touch(id, 0)
      |    Refresh.decide(repo.find(id), stamps.now()) match {
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |    Refresh.decide(repo.find(id), stamps.now()) match { // again
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  }
      |  def tryScrutinee(id: Int): Unit =
      |    Try { repo.touch(id, 1) } match { // try
      |      case Success(at) => repo.touch(id, 2)
      |      case Failure(error) => logger.warn(error)
      |      case Other => ()
      |    }
      |  def ioLambda(id: Int, found: Option[Int]): Unit =
      |    found.fold(0)(at => repo.touch(id, at)) match { // lambda
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at)
      |      case Changed(rating, at) => repo.update(id, rating, at)
      |    }
      |  def swapped(id: Int): Unit = {
      |    val admission = state.modify(_.admit(id, stamps)) // swap
      |    admission match {
      |      case Hold(card) => repo.touch(id, card)
      |      case Publish(at) => repo.update(id, 1, at)
      |      case Skip => ()
      |    }
      |  }
      |  def swapImpure(id: Int): Unit = {
      |    val admission = state.modify(_.admit(id, stamps)) // swapIo
      |    admission match {
      |      case Hold(card) => repo.touch(id, card)
      |      case Publish(at) => repo.update(id, 1, at)
      |      case Skip => ()
      |    }
      |  }
      |  def swapComputed(id: Int): Unit = {
      |    val admission = state.modify(_.admit(id, stamps) + 1) // swapSum
      |    admission match {
      |      case Hold(card) => repo.touch(id, card)
      |      case Publish(at) => repo.update(id, 1, at)
      |      case Skip => ()
      |    }
      |  }
      |  def swapTwoCalls(id: Int): Unit = {
      |    val admission = state.modify(s => { s.admit(id, stamps); s.admit(id, stamps) }) // swapTwo
      |    admission match {
      |      case Hold(card) => repo.touch(id, card)
      |      case Publish(at) => repo.update(id, 1, at)
      |      case Skip => ()
      |    }
      |  }
      |  def wholeFat(id: Int): Unit =
      |    Refresh.decide(repo.find(id), stamps.now()) match { // wholeFat
      |      case Unchanged => ()
      |      case Touched(at) => repo.touch(id, at + 1)
      |      case Changed(rating, at) => { repo.touch(id, at); repo.update(id, rating, at) }
      |    }
      |}
      |""".stripMargin

  private def marked(name: String): Int = dispatchSource.linesIterator.indexWhere(_.endsWith(s"// $name")) + 1
  private def effect(line: Int, called: String) = MixedMethods.Site(dispatchPath, line, "a.Dispatcher#m", s"a.$called -> java.time.Clock#instant")
  private val dispatchSites = Seq(effect(marked("decide"), "Repo#find"), effect(marked("decide"), "Stamps#now"), effect(marked("val"), "Repo#find"),
    effect(marked("further"), "Repo#find"), effect(marked("further") + 2, "Repo#touch"), effect(marked("effect"), "Repo#find"),
    effect(marked("call"), "Repo#find"), effect(marked("guarded"), "Repo#find"), effect(marked("parameter"), "Repo#touch"),
    effect(marked("library"), "Repo#touch"), effect(marked("beside"), "Repo#touch"), effect(marked("beside") + 1, "Repo#find"),
    effect(marked("inline"), "Repo#touch"), effect(marked("inline") + 1, "Repo#find"), effect(marked("fat") - 3, "Repo#find"),
    effect(marked("fat"), "Repo#touch"), effect(marked("fat"), "Repo#update"), effect(marked("computed") - 2, "Repo#find"),
    effect(marked("computed"), "Repo#touch"), effect(marked("again") - 5, "Repo#find"), effect(marked("again"), "Repo#find"),
    effect(marked("try"), "Repo#touch"), effect(marked("lambda"), "Repo#touch"),
    effect(marked("wholeFat"), "Repo#find"), effect(marked("wholeFat") + 2, "Repo#touch"), effect(marked("wholeFat") + 3, "Repo#touch"),
    effect(marked("wholeFat") + 3, "Repo#update"),
    effect(marked("swap") + 2, "Repo#touch"), effect(marked("swap") + 3, "Repo#update"),
    effect(marked("swapIo"), "Gate#admit"), effect(marked("swapIo") + 2, "Repo#touch"), effect(marked("swapIo") + 3, "Repo#update"),
    effect(marked("swapSum") + 2, "Repo#touch"), effect(marked("swapSum") + 3, "Repo#update"),
    effect(marked("swapTwo") + 2, "Repo#touch"), effect(marked("swapTwo") + 3, "Repo#update"))
  private lazy val dispatching = MixedMethods.of(QualityReport.measure(Seq(QualityReport.SourceFile(dispatchPath, dispatchSource))), dispatchSites, threshold = 3)
    .map(_.key.stripPrefix(s"$dispatchPath:Dispatcher.")).toSet
  private def rowOf(name: String): Int =
    MixedMethods.of(QualityReport.measure(Seq(QualityReport.SourceFile(dispatchPath, dispatchSource))), dispatchSites, threshold = 3)
      .find(_.key == s"$dispatchPath:Dispatcher.$name").map(_.decisions).getOrElse(0)

  "a thin dispatch" should "be no mixed row: a match on a decided value, called or bound, or on a parameter's own types" in {
    dispatching should not contain "thin"
    dispatching should not contain "throughVal"
    dispatching should not contain "parameter"
  }

  it should "stay a mixed row with a further decision, a guard, a decision on an effect's result or on a library type" in {
    dispatching shouldBe Set("furtherDecision", "onEffect", "onCallOfEffect", "guarded", "libraryParameter", "inline", "fatArm",
      "computedArm", "interleaved", "tryScrutinee", "ioLambda", "wholeFat", "swapImpure", "swapComputed", "swapTwoCalls")
  }

  it should "treat an atomic swap whose function is one pure call as a decided value (2026-12-04), and still count an impure or computing one" in {
    dispatching should not contain "swapped"
    // mutation: the same swap whose function performs an effect (its call is among the lines' effect sites), computes, or holds two calls
    rowOf("swapImpure") shouldBe 4
    rowOf("swapComputed") shouldBe 4
    rowOf("swapTwoCalls") shouldBe 4
  }

  it should "leave its dispatch's branches uncounted beside an inline decision, which still counts (the owner, 2026-12-04)" in {
    dispatching should not contain "beside"
    rowOf("inline") shouldBe 3
  }

  it should "count a fat arm (two effects), a computing arm and a decision after IO beside an inline decision in full" in {
    rowOf("fatArm") shouldBe 5
    rowOf("computedArm") shouldBe 5
    rowOf("interleaved") shouldBe 5
  }

  it should "count in full what the 2026-12-01 whole-dispatch exemption hid (2026-12-04): several effects in an arm, an IO lambda, a Try" in {
    rowOf("wholeFat") shouldBe 4
    rowOf("ioLambda") shouldBe 4
    rowOf("tryScrutinee") shouldBe 4
  }

  /** The dispatch beside an inline decision, mutated: each mutation the rule names must make it a mixed row again . */
  private val besideMethod = dispatchSource.linesIterator.slice(marked("beside") - 2, marked("beside") + 6).mkString("\n")
  private def mixedAfter(mutated: String): Set[String] = {
    val text = s"package a\n\nfinal class Dispatcher(repo: Repo, stamps: Stamps) {\n$mutated\n}\n"
    val at = text.linesIterator.indexWhere(_.endsWith("// beside")) + 1
    MixedMethods.of(QualityReport.measure(Seq(QualityReport.SourceFile(dispatchPath, text))),
      Seq(effect(at, "Repo#touch"), effect(at + 1, "Repo#find"), effect(at + 1, "Stamps#now"), effect(at + 3, "Repo#touch"),
        effect(at + 4, "Repo#update")) ++ (if (mutated.contains("repo.update(id, 0, at)")) Seq(effect(at + 3, "Repo#update")) else Nil),
      threshold = 3).map(_.key.stripPrefix(s"$dispatchPath:Dispatcher.")).toSet
  }

  "the mutation of a dispatch beside a decision" should "be none before, and a mixed row once an arm is fattened or a guard added" in {
    mixedAfter(besideMethod) shouldBe empty
    val fattened = besideMethod.replace("=> repo.touch(id, at)", "=> { repo.touch(id, at); repo.update(id, 0, at) }")
    val guarded = besideMethod.replace("case Touched(at) =>", "case Touched(at) if at > 1 =>")
    fattened should not be besideMethod
    guarded should not be besideMethod
    mixedAfter(fattened) shouldBe Set("beside")
    mixedAfter(guarded) shouldBe Set("beside")
  }

  /** The owner's 2026-12-17 decision ("2B"): one method a shape, each holding one effect site on its first body line. */
  private val countedPath = "worker/src/main/scala/a/Counted.scala"
  private val countedSource =
    """package a
      |
      |final class Counted(repo: Repo) {
      |  def monadicFor(id: Int): Future[Int] =
      |    for { a <- repo.find(id); b <- repo.find(a) } yield a + b
      |  def collectionFor(ids: Seq[Int]): Seq[Int] =
      |    for { id <- ids; b <- repo.all(id) } yield id + b
      |  def loopFor(id: Int): Unit =
      |    for (x <- repo.find(id)) println(x)
      |  def guardedFor(id: Int): Option[Int] =
      |    for { a <- repo.option(id); if a > 0 } yield a
      |  def literalFor(id: Int): List[Int] =
      |    for { x <- List(1, 2); y <- (1 to x).toList } yield repo.size(x + y)
      |  def twoArms(id: Int): Int =
      |    repo.option(id) match { case Some(a) => a + 1; case None => 0 }
      |  def twoArmsDispatched(id: Int): Int =
      |    repo.option(id) match { case Some(a) => a; case None => 0 }
      |  def defaultDispatched(id: Int): Int =
      |    repo.option(id) match { case Some(a) => a; case _ => 0 }
      |  def twoArmsDefault(id: Int): Int =
      |    repo.option(id) match { case Some(a) => a + 1; case _ => 0 }
      |  def threeArms(id: Int): Int =
      |    repo.size(id) match { case 1 => 1; case 2 => 4; case _ => id * id }
      |  def threeArmsNoDefault(id: Int): Int =
      |    repo.either(id) match { case Left(e) => 0; case Right(1) => 1; case Right(n) => n + 1 }
      |}
      |""".stripMargin

  /** Each method's counted decisions (its row's value at threshold 1) and its cyclomatic complexity; each match but the
   *  dispatched one has an arm computing, so it is no thin dispatch (ThinDispatch) and its count is its own. */
  private lazy val countedByShape: Map[String, (Int, Int)] = {
    val measured = QualityReport.measure(Seq(QualityReport.SourceFile(countedPath, countedSource)))
    val bodies = countedSource.linesIterator.zipWithIndex.collect {
      case (line, i) if line.startsWith("    ") && !line.startsWith("     ") => i + 1
    }.toSeq
    val rows = MixedMethods.of(measured, bodies.map(l => site(l).copy(path = countedPath)), threshold = 1)
    val cyclomatic = measured(countedPath).map(m => m.method.name -> m.method.cyclomatic).toMap
    rows.map(m => m.key.stripPrefix(s"$countedPath:Counted.") -> m.decisions).map { case (name, decisions) =>
      name -> (decisions, cyclomatic(name))
    }.toMap
  }

  "a for" should "count no decision when it sequences an effect, one when it loops over a collection" in {
    thePoint {
      countedByShape("monadicFor") shouldBe 1 -> 2
      countedByShape("collectionFor") shouldBe 2 -> 2
      countedByShape("literalFor") shouldBe 2 -> 2
    }
  }

  it should "count one for a for without yield (a foreach over anything) and one for a guard in a sequencing for" in {
    thePoint {
      countedByShape("loopFor") shouldBe 2 -> 2
      countedByShape("guardedFor") shouldBe 2 -> 3
    }
  }

  "a match" should "count one decision for two arms, like an if/else, and as before for three arms or more" in {
    thePoint {
      countedByShape("twoArms") shouldBe 2 -> 3
      countedByShape("twoArmsDefault") shouldBe 2 -> 2
      countedByShape("twoArmsDispatched") shouldBe 1 -> 3 // a thin dispatch on a pure call: its one decision leaves, no more
      countedByShape("defaultDispatched") shouldBe 1 -> 2 // its default arm was never a decision, so it leaves none
      countedByShape("threeArms") shouldBe 3 -> 3
      countedByShape("threeArmsNoDefault") shouldBe 4 -> 4
    }
  }
}
