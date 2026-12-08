package services.metrics

import ch.qos.logback.classic.{Level, Logger as LogbackLogger}
import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.LoggerFactory

/** The series `WorkerErrorLogRate` / `WebErrorLogRate` alert on: WARN and ERROR lines, counted by level, from zero. */
class LogLevelMetricsSpec extends AnyFlatSpec with Matchers {

  private val Error = """kinowo_worker_log_events_total{level="error"}"""
  private val Warn  = """kinowo_worker_log_events_total{level="warn"}"""

  // Its own logger, cut off from the root: parallel suites log to the root and would move the counts.
  private def isolated(): (LogbackLogger, PrometheusRegistry) = {
    val logger = LoggerFactory.getLogger(s"LogLevelMetricsSpec.${java.util.UUID.randomUUID()}").asInstanceOf[LogbackLogger]
    logger.setAdditive(false)
    logger.setLevel(Level.INFO)
    val registry = new PrometheusRegistry()
    LogLevelMetrics.worker(registry).attachTo(logger)
    (logger, registry)
  }

  private def sample(registry: PrometheusRegistry, series: String): Option[Double] =
    ExpositionSamples.sample(PrometheusExposition.render(registry), series.takeWhile(_ != '{'), series.dropWhile(_ != '{').stripPrefix("{").stripSuffix("}"))

  "LogLevelMetrics" should "seed both levels at zero, so the first ERROR is an increase from 0" in {
    val (_, registry) = isolated()
    sample(registry, Error) shouldBe Some(0.0)
    sample(registry, Warn) shouldBe Some(0.0)
  }

  it should "count each WARN and ERROR line by its level, and nothing below WARN" in {
    val (logger, registry) = isolated()
    logger.info("a line that is no failure")
    logger.warn("a failure the code handles by policy")
    logger.warn("another")
    logger.error("a failure that needs someone to act", new RuntimeException("boom"))
    sample(registry, Warn) shouldBe Some(2.0)
    sample(registry, Error) shouldBe Some(1.0)
  }

  it should "not count twice when a second wiring in the same process attaches to the same logger" in {
    val (logger, _) = isolated()
    val registry    = new PrometheusRegistry()
    LogLevelMetrics.worker(registry).attachTo(logger)
    logger.error("once")
    sample(registry, Error) shouldBe Some(1.0)
  }

  // The appender sits on the root logger and sees every enabled line of every thread: logback's AppenderBase takes a
  // monitor per line (`synchronized doAppend`), which would serialise all logging through it. The counter is atomic.
  it should "count without a lock every logging thread would queue on" in {
    val (logger, _) = isolated()
    val appenders = scala.jdk.CollectionConverters.IteratorHasAsScala(logger.iteratorForAppenders()).asScala.toList
    appenders should have size 1
    appenders.head shouldBe a [ch.qos.logback.core.UnsynchronizedAppenderBase[?]]
  }
}
