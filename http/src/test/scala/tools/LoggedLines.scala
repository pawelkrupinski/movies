package tools

import java.util.UUID

import scala.jdk.CollectionConverters.*

import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.classic.Level
import ch.qos.logback.core.read.ListAppender
import play.api.Logger

/** A [[play.api.Logger]] of its own name whose lines a spec reads back as `(level, message)`, lower-case levels -- the
 *  http module's capture, since testkit's `LogCapture` needs the clock-and-wait doubles http's specs cannot reach. */
final class LoggedLines {
  private val name     = s"logged-lines-${UUID.randomUUID()}"
  private val appender = new ListAppender[ILoggingEvent]()
  private val backing  = ClassLog.logbackLogger(name)
  backing.setLevel(Level.TRACE)
  backing.setAdditive(false)
  appender.setContext(backing.getLoggerContext)
  appender.start()
  backing.addAppender(appender)

  val logger: Logger = Logger(name)

  /** Every line so far, oldest first. */
  def lines: List[(String, String)] = appender.list.asScala.toList.map(e => e.getLevel.toString.toLowerCase(java.util.Locale.ROOT) -> e.getFormattedMessage)
  def at(level: String): List[String] = lines.collect { case (`level`, text) => text }
}
