package controllers

import java.time.{Clock, LocalDateTime}

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import ratchets.testsupport.Equivalence
import tools.FixtureTestWiring

/** The served-film gauges counted from the rows ([[MovieControllerService.servedFilms]]) against the frozen
 *  schedule-built reading (`WebMovieMetricsSamplingSpec`), over the checked-in read-model snapshot: Poland's 97
 *  cities, read through the corpus's day as its showtimes lapse, at its midnight and the next day. */
class WebMovieMetricsFixtureSpec extends AnyFlatSpec {

  private lazy val wiring = {
    val w = new FixtureTestWiring("08-06-2026")
    w.bootFromSnapshotOrPipeline()
    w
  }

  private val instants = Seq("2026-06-08T00:00", "2026-06-08T11:15", "2026-06-08T17:45", "2026-06-08T19:30",
    "2026-06-08T21:10", "2026-06-08T23:50", "2026-06-09T00:20", "2026-06-09T15:00", "2026-06-11T12:00")

  private def service(local: String): MovieControllerService = {
    val zone = Country.Poland.zone
    new MovieControllerService(wiring.webReadModel, Clock.fixed(LocalDateTime.parse(local).atZone(zone).toInstant, zone))
  }

  "the sampled gauges" should "be the ones the schedules read, over the fixture corpus through its day" in {
    val verdict = Equivalence.assertEquivalent[String](instants,
      frozen  = local => WebMovieMetricsSamplingSpec.scheduleBuiltReading(service(local), Country.Poland, WebMovieMetrics.PosterHostFloor),
      current = local => WebMovieMetricsSamplingSpec.sampledReading(service(local), Country.Poland, WebMovieMetrics.PosterHostFloor),
      minimum = instants.size)
    info(s"${verdict.compared} instants, ${verdict.distinct} distinct expositions")
  }
}
