package tools

import java.util.UUID
import java.util.concurrent.locks.LockSupport
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue}

import scala.jdk.CollectionConverters.*

import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.classic.{Level, Logger as LogbackLogger}
import ch.qos.logback.core.AppenderBase
import org.slf4j.LoggerFactory

/** The lines a production class logs on its own (shared, process-wide) logger, for a spec of what it says. Specs run
 *  concurrently on that logger, so a spec asks only for the lines naming a marker it made unique (its URL). The
 *  collecting appender is attached ONCE per logger, for good, and the attach is settled before it is handed out: a
 *  probe line is logged until this appender sees it, because an appender attached under a thread that is logging can
 *  miss events until logback publishes it (the race testkit's `LogCapture` documents). */
final class ClassLog private (logger: LogbackLogger) {
  private val events = new ConcurrentLinkedQueue[ILoggingEvent]()

  private val appender = new AppenderBase[ILoggingEvent] {
    override def append(event: ILoggingEvent): Unit = { event.prepareForDeferredProcessing(); events.add(event); () }
  }
  appender.setContext(logger.getLoggerContext)
  appender.start()
  logger.setLevel(Level.TRACE)
  logger.addAppender(appender)
  private val probe = s"class-log-probe-${UUID.randomUUID()}"
  (1 to 200).iterator.takeWhile(_ => !seen(probe)).foreach { _ => logger.info(probe); LockSupport.parkNanos(1000000L) }

  private def seen(marker: String): Boolean = events.asScala.exists(_.getFormattedMessage == marker)

  /** Runs `body`, then every event the logger has seen (all specs', as it is shared: filter by a marker of your own). */
  def during(body: => Unit): Seq[ILoggingEvent] = { body; events.asScala.toSeq }

  /** The `(level, message)` of every line so far that mentions `marker`, level lower-case, oldest first. */
  def about(marker: String): List[(String, String)] = mentioning(marker).map(said)

  /** The lines mentioning `marker` that `body` adds ON THIS THREAD: the logger is shared by every spec of the JVM, and a
   *  mutation run keeps one JVM across mutants, so a constant message an earlier test (or the unmutated run) logged would
   *  otherwise satisfy an assertion on the message the mutant has changed, and one a spec running beside this logs
   *  meanwhile would count as the body's own (Main #4147). */
  def addedBy(marker: String)(body: => Unit): List[(String, String)] = {
    val thread = Thread.currentThread().getName
    def own    = mentioning(marker).filter(_.getThreadName == thread)
    val before = own.size
    body
    own.drop(before).map(said)
  }

  private def mentioning(marker: String): List[ILoggingEvent] = events.asScala.toList.filter(_.getFormattedMessage.contains(marker))

  private def said(event: ILoggingEvent): (String, String) =
    event.getLevel.toString.toLowerCase(java.util.Locale.ROOT) -> event.getFormattedMessage
}

object ClassLog {
  /** A class's log, attached on first use (a lazy val runs its attach once, however many specs ask at once). */
  private final class Attached(name: String) { lazy val log: ClassLog = new ClassLog(logbackLogger(name)) }

  /** SLF4J hands a `SubstituteLogger` placeholder to a `getLogger` made while another thread is still initialising it
   *  (specs start in parallel); the real logger follows once initialisation completes, so wait for that. */
  private[tools] def logbackLogger(name: String): LogbackLogger = {
    val settled = (1 to 5000).iterator.map { _ => LockSupport.parkNanos(1000000L); LoggerFactory.getLogger(name) }
      .collectFirst { case real: LogbackLogger => real }
    settled.getOrElse(throw new IllegalStateException(s"logback never replaced the placeholder logger for $name"))
  }

  private val byName = new ConcurrentHashMap[String, Attached]()

  def of(cls: Class[?]): ClassLog = named(cls.getName.stripSuffix("$"))

  /** The log of the logger called `name`: an object's is its class name without the `$` (as Play's `Logging` names it). */
  def named(name: String): ClassLog = byName.computeIfAbsent(name, n => new Attached(n)).log
}
