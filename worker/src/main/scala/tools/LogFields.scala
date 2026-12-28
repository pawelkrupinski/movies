package tools

import scala.compiletime.asMatchable

import ch.qos.logback.classic.LoggerContext
import org.slf4j.{LoggerFactory, MDC}

/**
 * Fields on worker log lines beside their text — each one a VictoriaLogs field LogsQL filters and groups on, once
 * [[JsonLineEncoder]] has written the line as JSON:
 *  - [[stampBuild]]: the image's commit, as `build`, on EVERY line from the boot on — what ties a line to a deploy;
 *  - [[within]]: fields on every line a block logs on its thread (the MDC) — a projection's `projection_id`;
 *  - [[logInfo]] / [[logWarn]]: fields of one line (SLF4J key-value pairs) — a take change's `kind`, `basis`, `venue`, ….
 */
object LogFields {
  /** The field every worker line carries its image's commit in. */
  val Build = "build"

  /** Put `commit` on every line this process logs from now on, as [[Build]]. */
  def stampBuild(commit: String): Unit = LoggerFactory.getILoggerFactory match {
    case context: LoggerContext => stamp(context, commit)
    case _                      => ()
  }

  /** [[stampBuild]] on `context` — the process's own, or a spec's. */
  def stamp(context: LoggerContext, commit: String): Unit = context.putProperty(Build, commit)

  /** Run `body` with `fields` on every line it logs on this thread, the fields it found there put back after. */
  def within[A](fields: (String, String)*)(body: => A): A = {
    val before = fields.map { case (key, _) => key -> Option(MDC.get(key)) }
    fields.foreach { case (key, value) => MDC.put(key, value) }
    try body
    finally before.foreach { case (key, was) => was.fold(MDC.remove(key))(MDC.put(key, _)) }
  }

  /** This thread's [[within]] fields, to run work handed to another thread [[carrying]] them. */
  def current(): Map[String, String] = Option(MDC.getCopyOfContextMap).fold(Map.empty[String, String])(m =>
    scala.jdk.CollectionConverters.MapHasAsScala(m).asScala.toMap)

  /** Run `body` with `fields` (another thread's [[current]]) on every line it logs. */
  def carrying[A](fields: Map[String, String])(body: => A): A = within(fields.toSeq*)(body)

  /** Log `message` at INFO with `fields`: a `None` or `null` value leaves its field out, a `Some` is its value. */
  def logInfo(logger: org.slf4j.Logger, message: String, fields: Iterable[(String, Any)]): Unit =
    if logger.isInfoEnabled then withPairs(logger.atInfo(), fields).log(message)

  /** [[logInfo]], at WARN. */
  def logWarn(logger: org.slf4j.Logger, message: String, fields: Iterable[(String, Any)]): Unit =
    if logger.isWarnEnabled then withPairs(logger.atWarn(), fields).log(message)

  /** A field's value: none when the field is `None` or `null` (a `Some` is its content). */
  private def present(value: Any): Option[Any] = value.asMatchable match {
    case Some(inner)  => Option(inner)
    case _: None.type => None
    case other        => Option(other)
  }

  private def withPairs(builder: org.slf4j.spi.LoggingEventBuilder, fields: Iterable[(String, Any)]): org.slf4j.spi.LoggingEventBuilder = {
    fields.foreach { case (key, value) => present(value).foreach(builder.addKeyValue(key, _)) }
    builder
  }
}
