package modules

import ch.qos.logback.classic.{Level, LoggerContext}
import ch.qos.logback.classic.joran.JoranConfigurator
import ch.qos.logback.core.FileAppender
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.Logger.ROOT_LOGGER_NAME
import services.movies.RemovalAudit
import tools.LogCapture

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/**
 * Guards that [[RemovalAudit]]'s INFO lines actually REACH an appender.
 *
 * The audit stream deliberately uses a fixed name (`kinowo.removal-audit`) rather
 * than a class logger, so none of the `services` / `clients` / `modules` levels in
 * `logback-base.xml` cover it — it inherits whatever the root has. With the root at
 * WARN that made every `filmRemoved` / `filmsRemoved` / `cardRemoved` call a silent
 * no-op: the audit trail added in 4f0c24ccf (2026-07-20) never emitted a single
 * line, and the 2026-07-27 `UnscreenedCleanup` that dropped 245 German rows was
 * only attributable because that class happens to log a summary of its own.
 *
 * Two levels of guard, because a level typo can break either independently:
 * behaviourally (a real call lands on the root's appenders under the config the
 * tests run with) and structurally (the prod `logback.xml` resolves the same way).
 */
class RemovalAuditLoggingSpec extends AnyFlatSpec with Matchers {

  "RemovalAudit" should "emit its 'N films removed' line to the root appenders" in {
    // No level override: the point is that the CONFIGURED level lets the line reach
    // the root appenders, which a forced DEBUG would answer for us.
    val captured = LogCapture.capture(ROOT_LOGGER_NAME) {
      RemovalAudit.filmsRemoved("unscreened-cleanup", Seq("Ein Film (2026)"), reason = "no-current-screenings")
    }

    val audited = captured.filter(_.getLoggerName == RemovalAudit.LoggerName)
    audited.map(_.getFormattedMessage) should contain(
      "[unscreened-cleanup] 1 film(s) removed: reason=no-current-screenings ids=[Ein Film (2026)]")
  }

  "the worker logback.xml" should s"leave ${RemovalAudit.LoggerName} at INFO or finer" in {
    // The FILE appender opens its file when configured: rooted in a temp directory, never the checkout's ./logs.
    val directory = Files.createTempDirectory("kinowo-removal-audit-log")
    val ctx = new LoggerContext()
    ctx.putProperty("KINOWO_LOG_DIR", directory.toString)
    try {
      val configurator = new JoranConfigurator()
      configurator.setContext(ctx)
      configurator.doConfigure(getClass.getResourceAsStream("/logback.xml"))

      ctx.getLogger(RemovalAudit.LoggerName).getEffectiveLevel.toInt should be <= Level.INFO.toInt
      Path.of(ctx.getLogger(ROOT_LOGGER_NAME).getAppender("FILE").asInstanceOf[FileAppender[?]].getFile)
        .toAbsolutePath.toString should startWith(directory.toAbsolutePath.toString)
    } finally {
      ctx.stop()
      Files.walk(directory).iterator().asScala.toSeq.reverse.foreach(p => Files.deleteIfExists(p))
    }
  }
}
