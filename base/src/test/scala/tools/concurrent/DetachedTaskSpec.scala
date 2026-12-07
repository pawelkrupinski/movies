package tools.concurrent

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class DetachedTaskSpec extends AnyFlatSpec with Matchers {

  "DetachedTask.run" should "run the task beside the caller on a thread named for it, then leave nothing to stop" in {
    val ranOn = new AtomicReference[Thread]()
    val done  = new CountDownLatch(1)
    DetachedTask.run("detached-probe")(() => { ranOn.set(Thread.currentThread()); done.countDown() })
    done.await(60, TimeUnit.SECONDS) shouldBe true
    val thread = ranOn.get
    thread should not be Thread.currentThread()
    thread.getName shouldBe "detached-probe-0"
    thread.join(60000L)
    thread.isAlive shouldBe false
  }
}
