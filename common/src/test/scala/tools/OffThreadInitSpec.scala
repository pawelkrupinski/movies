package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class OffThreadInitSpec extends AnyFlatSpec with Matchers {

  "OffThreadInit.start" should "run the body beside the caller on a thread named for it, then leave nothing to stop" in {
    val ranOn = new AtomicReference[Thread]()
    val done  = new CountDownLatch(1)
    OffThreadInit.start("init-probe") { ranOn.set(Thread.currentThread()); done.countDown() }
    done.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    val thread = ranOn.get
    thread should not be Thread.currentThread()
    thread.getName shouldBe "init-probe-0"
    thread.join(SpecTimeouts.Io.toMillis)
    thread.isAlive shouldBe false
  }
}
