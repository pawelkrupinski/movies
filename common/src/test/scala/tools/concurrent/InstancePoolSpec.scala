package tools.concurrent

import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class InstancePoolSpec extends AnyFlatSpec with Matchers {
  private final class Counted(made: AtomicInteger) { val id: Int = made.incrementAndGet() }

  "an InstancePool" should "lend the one instance it made to each caller in turn" in {
    val made = new AtomicInteger
    val pool = new InstancePool(() => new Counted(made))
    val ids  = Seq.fill(3)(pool.use(_.id))
    ids shouldBe Seq(1, 1, 1)
    pool.idleCount shouldBe 1
  }

  it should "lend a second instance to a call made while the first is out, and take both back" in {
    val made = new AtomicInteger
    val pool = new InstancePool(() => new Counted(made))
    val (outer, inner) = pool.use(one => (one.id, pool.use(_.id)))
    (outer, inner) shouldBe (1 -> 2)
    pool.idleCount shouldBe 2
  }

  it should "take an instance back when the work fails" in {
    val pool = new InstancePool(() => new Counted(new AtomicInteger))
    an[IllegalStateException] should be thrownBy pool.use(_ => throw new IllegalStateException("boom"))
    pool.idleCount shouldBe 1
  }
}
