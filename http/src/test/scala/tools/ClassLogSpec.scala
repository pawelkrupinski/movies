package tools

import java.util.UUID
import java.util.concurrent.CompletableFuture

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.LoggerFactory

class ClassLogSpec extends AnyFlatSpec with Matchers {
  private val name = s"class-log-spec-${UUID.randomUUID()}"
  private val log  = ClassLog.named(name)

  // Main #4147: two breaker specs, side by side, each made the breaker log its one constant line, and the one asserting
  // on what it had added read both.
  "the lines a body adds" should "be this thread's alone, whatever a spec running beside it logs meanwhile" in {
    val logger = LoggerFactory.getLogger(name)
    logger.error("could not keep it") // an earlier test's
    log.addedBy("could not keep it") {
      CompletableFuture.runAsync(() => logger.error("could not keep it")).join() // another spec's, on its own thread
      logger.error("could not keep it")
    } shouldBe List("error" -> "could not keep it")
  }
}
