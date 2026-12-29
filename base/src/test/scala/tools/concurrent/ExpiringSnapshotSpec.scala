package tools.concurrent

import java.util.concurrent.{CountDownLatch, Executors, Future, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ExpiringSnapshotSpec extends AnyFlatSpec with Matchers {
  private val always: Option[Int] => Boolean = _ => true
  private val pool = Executors.newCachedThreadPool()

  /** A refresh answering `value`, started on the pool and held inside `refresh` until `release` counts down. */
  private final case class HeldRefresh(answer: Future[Option[Int]], release: CountDownLatch)

  private def refreshHeldInside(snapshot: ExpiringSnapshot[Int], value: Int): HeldRefresh = {
    val inside, release = new CountDownLatch(1)
    val answer = pool.submit(() => snapshot.get(always) { inside.countDown(); release.await(); Some(value) })
    inside.await(_root_.tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    HeldRefresh(answer, release)
  }

  private def answerOf[A](future: Future[A]): A = future.get(_root_.tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)

  "ExpiringSnapshot" should "answer a rival from the last value while one caller refreshes" in {
    val snapshot = new ExpiringSnapshot[Int]
    snapshot.get(always)(Some(1)) shouldBe Some(1)
    val refresher = refreshHeldInside(snapshot, 2)
    snapshot.get(always)(fail("a rival must not refresh")) shouldBe Some(1)   // not blocked behind the refresh
    refresher.release.countDown()
    answerOf(refresher.answer) shouldBe Some(2)
    snapshot.peek shouldBe Some(2)
  }

  it should "make a rival with no value yet wait for the refresh under way" in {
    val snapshot = new ExpiringSnapshot[Int]
    val refresher = refreshHeldInside(snapshot, 7)
    val rival = pool.submit(() => snapshot.get(_.isEmpty)(fail("a rival must not refresh")))
    refresher.release.countDown()
    answerOf(refresher.answer) shouldBe Some(7)
    answerOf(rival) shouldBe Some(7)
  }

  it should "not refresh again when the refresh under way ends between a rival's read and its turn" in {
    val snapshot = new ExpiringSnapshot[Int]
    val refresher = refreshHeldInside(snapshot, 7)
    // The rival reads no value, then the refresh ends (value held, nothing in flight) before the rival's turn: the
    // interleaving Main #3609 hit by chance, here forced by the rival's staleness check.
    val rivalSawNothing: Option[Int] => Boolean = seen => {
      if seen.isEmpty then {
        refresher.release.countDown()
        answerOf(refresher.answer) shouldBe Some(7)
      }
      seen.isEmpty
    }
    snapshot.get(rivalSawNothing)(fail("a rival must not refresh")) shouldBe Some(7)
  }

  it should "keep the last value when a refresh fails, and refresh again past the staleness" in {
    val snapshot = new ExpiringSnapshot[Int]
    snapshot.get(always)(Some(1))
    snapshot.get(always)(None) shouldBe Some(1)
    snapshot.get(_ => false)(fail("fresh")) shouldBe Some(1)
    snapshot.clearIf(_ == 1)
    snapshot.peek shouldBe None
    snapshot.get(always)(Some(3)) shouldBe Some(3)
  }

  it should "let the next caller refresh after a refresh threw" in {
    val snapshot = new ExpiringSnapshot[Int]
    an[IllegalStateException] should be thrownBy snapshot.get(always)(throw new IllegalStateException("boom"))
    snapshot.get(always)(Some(5)) shouldBe Some(5)
  }
}
