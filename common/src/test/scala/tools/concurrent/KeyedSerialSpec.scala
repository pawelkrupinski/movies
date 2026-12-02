package tools.concurrent

import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, CyclicBarrier, Executor, Executors, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class KeyedSerialSpec extends AnyFlatSpec with Matchers {
  private val pool    = Executors.newFixedThreadPool(4)
  private val timeout = _root_.tools.SpecTimeouts.Io.toMillis
  private def await(latch: CountDownLatch): Unit = latch.await(timeout, TimeUnit.MILLISECONDS) shouldBe true

  /** Holds every job it is given until the test runs it: what is queued is what the chain has let through. */
  private final class ManualExecutor extends Executor {
    val queued = new ConcurrentLinkedQueue[Runnable]
    def execute(job: Runnable): Unit = queued.add(job)
    def runNext(): Unit = queued.poll().run()
  }

  "KeyedSerial" should "let a key's next job through only once the one before it has finished, in submission order" in {
    val executor = new ManualExecutor
    val serial   = new KeyedSerial[String](executor)
    val order    = new ConcurrentLinkedQueue[String]
    val futures  = Seq("first", "second", "third").map(name => serial.submit(Seq("k"))(order.add(name)))
    executor.queued.size shouldBe 1
    executor.runNext(); executor.queued.size shouldBe 1
    executor.runNext(); executor.runNext()
    futures.foreach(_.get(timeout, TimeUnit.MILLISECONDS))
    order.toArray.toSeq shouldBe Seq("first", "second", "third")
  }

  it should "run another key's job while one key's job is held mid-write" in {
    val serial = new KeyedSerial[String](pool)
    val inside, release = new CountDownLatch(1)
    val held = serial.submit(Seq("a")) { inside.countDown(); await(release) }
    await(inside)
    serial.run("b")(42) shouldBe 42
    release.countDown()
    held.get(timeout, TimeUnit.MILLISECONDS)
  }

  it should "hold no entry once its work is done" in {
    val executor = new ManualExecutor
    val serial   = new KeyedSerial[String](executor)
    val futures  = Seq(serial.submit(Seq("a", "b"))(1), serial.submit(Seq("a"))(2), serial.submit(Seq("c"))(3))
    serial.inFlight shouldBe 3
    while (!executor.queued.isEmpty) executor.runNext()
    futures.map(_.get(timeout, TimeUnit.MILLISECONDS)) shouldBe Seq(1, 2, 3)
    serial.inFlight shouldBe 0
  }

  it should "keep a job on several keys behind each key's earlier jobs, and the later jobs of each behind it" in {
    val serial = new KeyedSerial[String](pool)
    val insideA, releaseA = new CountDownLatch(1)
    val order = new ConcurrentLinkedQueue[String]
    val first = serial.submit(Seq("a"))  { insideA.countDown(); await(releaseA); order.add("a-first") }
    await(insideA)
    val batch = serial.submit(Seq("a", "b"))(order.add("batch"))
    val later = serial.submit(Seq("b"))(order.add("b-later"))
    order.isEmpty shouldBe true
    releaseA.countDown()
    Seq(first, batch, later).foreach(_.get(timeout, TimeUnit.MILLISECONDS))
    order.toArray.toSeq shouldBe Seq("a-first", "batch", "b-later")
  }

  it should "never deadlock multi-key jobs that name their keys in crossing orders, against single-key jobs too" in {
    val serial  = new KeyedSerial[String](pool)
    val rounds  = 200
    val barrier = new CyclicBarrier(3)
    def submitter(keys: Seq[String]) = pool.submit[Unit](() => (1 to rounds).foreach { _ =>
      barrier.await(timeout, TimeUnit.MILLISECONDS)
      serial.run(keys)(())
      serial.run(keys.head)(())
    })
    val crossing = Seq(submitter(Seq("a", "b")), submitter(Seq("b", "a")), submitter(Seq("b", "a")))
    crossing.foreach(_.get(timeout, TimeUnit.MILLISECONDS))
    serial.inFlight shouldBe 0
  }

  it should "hand a failure back to its caller and still run the next job on the key" in {
    val executor = new ManualExecutor
    val serial   = new KeyedSerial[String](executor)
    val failing  = serial.submit(Seq("a"))(throw new IllegalStateException("boom"))
    val next     = serial.submit(Seq("a"))(7)
    while (!executor.queued.isEmpty) executor.runNext()
    next.get(timeout, TimeUnit.MILLISECONDS) shouldBe 7
    failing.isCompletedExceptionally shouldBe true
    an[IllegalStateException] should be thrownBy new KeyedSerial[String](pool).run("a")(throw new IllegalStateException("boom"))
  }

  it should "run a job on keys it already holds at once, inline, and hand back its failure" in {
    val serial = new KeyedSerial[String](pool)
    serial.run("a")(serial.run("a")(1) + 1) shouldBe 2
    serial.run(Seq("a", "b"))(serial.run("b")(1) + serial.run(Seq("b", "a"))(1)) shouldBe 2
    serial.run("a")(an[IllegalStateException] should be thrownBy serial.run("a")(throw new IllegalStateException("boom")))
    serial.run("a")(3) shouldBe 3
    serial.inFlight shouldBe 0
  }

  it should "not hold its one linking writer while a caller-runs job is mid-write, so another thread's key still links and runs" in {
    val serial = KeyedSerial.callerRuns[String]
    val inside, release = new CountDownLatch(1)
    val held = pool.submit[Unit](() => serial.run("a") { inside.countDown(); await(release) })
    await(inside)
    serial.run("b")(42) shouldBe 42
    release.countDown()
    held.get(timeout, TimeUnit.MILLISECONDS)
  }
}
