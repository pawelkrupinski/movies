package services.identityprojection

import java.util.concurrent.ConcurrentLinkedQueue

import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A count off the projection's path: the latest submission alone waits, one that came while it counted is handed on, and
 *  a heap under pressure or a failing count is said under the count's name. */
class OffThreadCountSpec extends AnyFlatSpec with Matchers {
  private val loggerName = "test.off-thread-count"
  private val logger     = play.api.Logger(loggerName)

  private final class Queued {
    private val tasks = new ConcurrentLinkedQueue[Runnable]
    val runner: java.util.concurrent.Executor = task => { tasks.add(task); () }
    def drain(): Unit = Iterator.continually(tasks.poll()).takeWhile(_ != null).foreach(_.run())
  }

  "A count" should "count the latest submission alone, and the one that came while it counted next" in {
    val queued  = new Queued
    val counted = scala.collection.mutable.ListBuffer.empty[Int]
    lazy val count: OffThreadCount[Int] = new OffThreadCount[Int]("test count", logger, queued.runner, () => false)(n => {
      counted += n
      if (n == 2) count.submit(3)
    })
    count.submit(1)
    count.submit(2)
    queued.drain()
    counted.toSeq shouldBe Seq(2, 3)
  }

  it should "say it was not counted while the heap is near its limit, and that counting failed when it did" in {
    val queued = new Queued
    val pressed = tools.LogCapture.capture(loggerName, Some(Level.INFO))(
      { new OffThreadCount[Int]("test count", logger, queued.runner, () => true)(_ => ()).submit(1); queued.drain() })
    pressed.map(e => (e.getLevel.toString, e.getFormattedMessage)) shouldBe
      Seq(("INFO", "test count: not counted, the heap is near its limit; the next projection of the corpus counts"))
    val failed = tools.LogCapture.capture(loggerName, Some(Level.INFO))(
      { new OffThreadCount[Int]("test count", logger, queued.runner, () => false)(_ => throw new IllegalStateException("boom")).submit(1); queued.drain() })
    failed.map(e => (e.getLevel.toString, e.getFormattedMessage)) shouldBe Seq(("WARN", "test count: counting failed"))
  }
}
