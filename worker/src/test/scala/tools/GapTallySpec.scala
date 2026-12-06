package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GapTallySpec extends AnyFlatSpec with Matchers {

  "GapTally" should "count every gap in all, and on the calling thread only the ones it met itself" in {
    val tally = new GapTally
    tally.met()
    val pool = java.util.concurrent.Executors.newSingleThreadExecutor()
    try pool.submit(new Runnable { def run(): Unit = { tally.met(); tally.met() } }).get(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
    finally { val _ = pool.shutdownNow() }
    tally.met()
    (tally.total, tally.mine) shouldBe ((4L, 2L))
  }
}
