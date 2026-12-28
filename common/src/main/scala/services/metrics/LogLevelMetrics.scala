package services.metrics

import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.classic.{Level, Logger as LogbackLogger}
import ch.qos.logback.core.UnsynchronizedAppenderBase
import io.prometheus.metrics.core.metrics.Counter
import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.slf4j.{Logger, LoggerFactory}

/**
 * `kinowo_<tier>_log_events_total{level}` -- how many WARN and ERROR lines this process has logged, counted
 * by an appender on the root logger. ERROR is the line of the log-level rule (CLAUDE.md, "Log levels": a failure that
 * needs someone to act), so `WorkerErrorLogRate` / `WebErrorLogRate` (infra/nix/files/monitoring/rules/app-errors.rules) alert on its rate,
 * per app (the scrape labels it with its country), with no log-store query in between. Both series are seeded at 0 so the first ERROR is an
 * increase from 0 that `increase()` sees.
 *
 * Each family is spelt whole in [[LogLevelMetrics.worker]] / [[LogLevelMetrics.web]], so the metric-coverage scans
 * can see it.
 */
final class LogLevelMetrics private (registry: PrometheusRegistry, familyName: String) {

  // The client auto-appends `_total`, so the family is declared without it.
  private val events: Counter = Counter.builder()
    .name(familyName)
    .help("WARN and ERROR lines this process logged, by level. ERROR needs someone to act, WARN is a " +
      "failure the code handles by policy (CLAUDE.md, Log levels). ZERO ERROR IS THE HEALTHY READING.")
    .labelNames("level")
    .register(registry)

  LogLevelMetrics.Counted.foreach(level => events.labelValues(level.toString.toLowerCase(java.util.Locale.ROOT)))

  /** Counts what the ROOT logger's appenders receive (so a line a logger's own level drops is not counted). */
  def attach(): LogLevelMetrics = attachTo(LogLevelMetrics.root())

  /** Counts what `logger`'s appenders receive, replacing an appender of an earlier wiring on it: logback's context is
   *  process-global, so a second wiring (a test's) must not count twice. */
  def attachTo(logger: LogbackLogger): LogLevelMetrics = {
    Option(logger.getAppender(LogLevelMetrics.AppenderName)).foreach { stale => logger.detachAppender(stale); stale.stop() }
    val appender = new LogLevelMetrics.CountingAppender(level => events.labelValues(level.toString.toLowerCase(java.util.Locale.ROOT)).inc())
    appender.setName(LogLevelMetrics.AppenderName)
    appender.setContext(logger.getLoggerContext)
    appender.start()
    logger.addAppender(appender)
    this
  }
}

object LogLevelMetrics {
  private val AppenderName = "kinowo-log-level-metrics"

  private def root(): LogbackLogger = LoggerFactory.getLogger(Logger.ROOT_LOGGER_NAME) match {
    case logback: LogbackLogger => logback
    case other                  => throw new IllegalStateException(s"logging is not logback (${other.getClass.getName})")
  }

  /** The levels that are counted: the failures. */
  val Counted: Seq[Level] = Seq(Level.WARN, Level.ERROR)

  def worker(registry: PrometheusRegistry): LogLevelMetrics =
    new LogLevelMetrics(registry, "kinowo_worker_log_events")

  def web(registry: PrometheusRegistry): LogLevelMetrics =
    new LogLevelMetrics(registry, "kinowo_web_log_events")

  // Unsynchronized: on the root logger it sees every enabled line of every thread, and `AppenderBase` takes a monitor per
  // line (its `doAppend` is `synchronized`); the counter it bumps is atomic already.
  private final class CountingAppender(count: Level => Unit) extends UnsynchronizedAppenderBase[ILoggingEvent] {
    override def append(event: ILoggingEvent): Unit = if Counted.contains(event.getLevel) then count(event.getLevel)
  }
}
