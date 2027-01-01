package tools

import ch.qos.logback.classic.{Level, LoggerContext}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.{LoggerFactory, MDC}
import ratchets.testsupport.ThePoint.thePoint

import scala.jdk.CollectionConverters.*

/** The fields a worker log line carries beside its text: the build on every line, the MDC a block runs under, and one
 *  line's key-value pairs. Covers existing behaviour; no production change. */
class LogFieldsSpec extends AnyFlatSpec with Matchers {

  "within" should "put the fields on the thread for the body and the values it found there back after" in {
    MDC.put("kept", "outer")
    try {
      val inside = LogFields.within("kept" -> "inner", "fresh" -> "new") { LogFields.current() }

      inside shouldBe Map("kept" -> "inner", "fresh" -> "new")
      MDC.get("kept") shouldBe "outer"
      thePoint {
        MDC.get("fresh") shouldBe null
      }
    } finally MDC.remove("kept")
  }

  "carrying" should "run work on another thread under the fields the first thread held" in {
    val seen = LogFields.within("projection_id" -> "p1") { LogFields.current() }

    LogFields.carrying(seen)(LogFields.current()) shouldBe Map("projection_id" -> "p1")
    LogFields.current() shouldBe empty
  }

  private val loggerName = classOf[LogFieldsSpec].getName

  private def pairs(events: Seq[ch.qos.logback.classic.spi.ILoggingEvent]): Seq[Map[String, String]] =
    events.map(_.getKeyValuePairs.asScala.map(p => p.key -> String.valueOf(p.value)).toMap)

  "logInfo and logWarn" should "log one line with its fields, leaving out a None or a null and unwrapping a Some" in {
    val logger = LoggerFactory.getLogger(loggerName)
    val events = LogCapture.capture(loggerName, Some(Level.INFO)) {
      LogFields.logInfo(logger, "taken", Seq("kind" -> "lost", "basis" -> Some("own"), "venue" -> None, "film" -> null, "tmdb" -> 501))
      LogFields.logWarn(logger, "slow", Seq("seconds" -> 3))
    }

    events.map(e => (e.getLevel, e.getFormattedMessage)) shouldBe Seq((Level.INFO, "taken"), (Level.WARN, "slow"))
    pairs(events) shouldBe Seq(Map("kind" -> "lost", "basis" -> "own", "tmdb" -> "501"), Map("seconds" -> "3"))
  }

  it should "log nothing when the level is off" in {
    val logger = LogCapture.logbackLogger(loggerName)
    val events = LogCapture.capture(loggerName, Some(Level.ERROR)) {
      LogFields.logInfo(logger, "taken", Seq("kind" -> "lost"))
      LogFields.logWarn(logger, "slow", Seq("kind" -> "lost"))
    }

    events shouldBe empty
  }

  "stampBuild" should "set the build property on the process's logger context" in {
    val context  = LoggerFactory.getILoggerFactory.asInstanceOf[LoggerContext]
    val previous = Option(context.getProperty(LogFields.Build))
    try {
      LogFields.stampBuild("abc123def")

      context.getProperty(LogFields.Build) shouldBe "abc123def"
    } finally previous.fold(context.putProperty(LogFields.Build, null))(context.putProperty(LogFields.Build, _))
  }
}
