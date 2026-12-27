package modules

import ch.qos.logback.classic.{Level, LoggerContext}
import ch.qos.logback.classic.joran.JoranConfigurator
import ch.qos.logback.core.FileAppender
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.Logger.ROOT_LOGGER_NAME
import services.movies.RemovalAudit
import tools.ScratchDirectories

import java.nio.file.Path

/**
 * Guards that the worker's logback config lets [[RemovalAudit]]'s INFO lines REACH an appender.
 *
 * The audit stream deliberately uses a fixed name (`kinowo.removal-audit`) rather
 * than a class logger, so none of the `services` / `clients` / `modules` levels in
 * `logback-base.xml` cover it — it inherits whatever the root has. With the root at
 * WARN that made every `filmRemoved` / `filmsRemoved` / `cardRemoved` call a silent
 * no-op: the audit trail added in 4f0c24ccf (2026-07-20) never emitted a single
 * line, and the 2026-07-27 `UnscreenedCleanup` that dropped 245 German rows was
 * only attributable because that class happens to log a summary of its own.
 *
 * The guard is structural: the prod `logback.xml` resolves the audit logger at INFO or finer.
 */
class RemovalAuditLoggingSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  "the worker logback.xml" should s"leave ${RemovalAudit.LoggerName} at INFO or finer" in {
    // The FILE appender opens its file when configured: rooted in a temp directory, never the checkout's ./logs.
    val directory = tempDirectory("kinowo-removal-audit-log")
    val ctx = new LoggerContext()
    ctx.putProperty("KINOWO_LOG_DIR", directory.toString)
    try {
      val configurator = new JoranConfigurator()
      configurator.setContext(ctx)
      configurator.doConfigure(getClass.getResourceAsStream("/logback.xml"))

      ctx.getLogger(RemovalAudit.LoggerName).getEffectiveLevel.toInt should be <= Level.INFO.toInt
      Path.of(ctx.getLogger(ROOT_LOGGER_NAME).getAppender("FILE").asInstanceOf[FileAppender[?]].getFile)
        .toAbsolutePath.toString should startWith(directory.toAbsolutePath.toString)
    } finally ctx.stop()
  }
}
