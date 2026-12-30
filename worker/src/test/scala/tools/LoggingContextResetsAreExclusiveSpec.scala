package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A spec that resets the JVM-global logback context does it inside [[LogCapture.exclusively]].
 *
 * The class of failure: `RequestHeaderSizeSpec` stopped a Play server and reset logback while another suite's
 * [[LogCapture]] was mid-run, which detached the capture hub: the capture kept the lines logged before the reset and lost
 * the ones after it (2026-12-30, MongoUserRepositoriesUnreachableSpec: the index ERROR was kept, the write ERROR after it
 * was not). The exclusive lock makes the reset wait for every capture in flight and holds new ones back.
 */
class LoggingContextResetsAreExclusiveSpec extends AnyFlatSpec with Matchers {

  import ScalaSourceScan.{TestRoots, specCode}

  private val Reset = """\bgetILoggerFactory\b[\s\S]*?\.reset\(\)""".r

  private[tools] def resetsOutsideExclusively(src: String): Boolean =
    Reset.findFirstIn(src).isDefined && !src.contains("LogCapture.exclusively")

  "the matcher" should "flag a logback reset with no exclusive section and pass one inside it" in {
    resetsOutsideExclusively("val l = LoggerFactory.getILoggerFactory.asInstanceOf[LoggerContext]\nl.reset()") shouldBe true
    resetsOutsideExclusively("LogCapture.exclusively { LoggerFactory.getILoggerFactory.asInstanceOf[LoggerContext].reset() }") shouldBe false
    resetsOutsideExclusively("LoggerFactory.getLogger(name).info(\"x\")") shouldBe false
  }

  "test sources" should "reset the logback context only inside LogCapture.exclusively" in {
    val sources  = specCode(TestRoots)
    val offenders = sources.collect { case (path, src) if resetsOutsideExclusively(src) => path.toString }
    sources.size should be > 100
    withClue("Wrap the reset (and any server stop that shuts logback down) in tools.LogCapture.exclusively { ... }:\n" + offenders.mkString("\n") + "\n") {
      offenders shouldBe empty
    }
  }
}
