package services.movies

import models.{CinemaShowing, FilmId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The ERROR lines of `common`'s change-stream fan-out, tick wrapper, write wrapper and venue roster, which `common`'s own
 *  tests cannot assert (they have no testkit). Each is what infra's WorkerErrorLogRate counts, so someone reads the line
 *  and acts on it: its text and level are asserted, with the name that tells the reader which stream, tick or store. */
class CommonErrorLogsSpec extends AnyFlatSpec with Matchers {
  private def boom = new IllegalStateException("boom")
  private def errors(loggerName: String)(body: => Unit): Seq[String] = _root_.tools.LogCapture.errorsThisThread(loggerName)(body)

  "a change-stream listener that throws" should "be logged at ERROR for an upsert, a part and a delete, and the others still run" in {
    val fanout = new ChangeStreamFanout[String, String]("films")
    fanout.register(_ => throw boom, _ => throw boom, _ => throw boom)
    val lines = errors(classOf[ChangeStreamFanout[?, ?]].getName) {
      fanout.dispatchUpsert("film-1")
      fanout.dispatchPart("part-1")
      fanout.dispatchDelete(FilmId("film-1"))
    }
    thePoint {
      lines shouldBe Seq("films change-stream apply failed: java.lang.IllegalStateException: boom",
        "films change-stream part apply failed: java.lang.IllegalStateException: boom",
        "films change-stream delete apply failed: java.lang.IllegalStateException: boom")
    }
  }

  "a scheduled tick that throws" should "be logged at ERROR by name, whether recorded or not" in {
    val logger = play.api.Logger("services.movies.CommonErrorLogsSpec.tick")
    val lines  = errors(logger.logger.getName) {
      _root_.tools.ScheduledTick.logged("rating-refresh", logger)(throw boom)
      _root_.tools.ScheduledTick.recorded("share-cards", _root_.scala.concurrent.duration.DurationInt(1).minute, logger, _root_.tools.TickRecorder.Unrecorded)(throw boom)
    }
    thePoint {
      lines shouldBe Seq("rating-refresh tick failed: java.lang.IllegalStateException: boom",
        "share-cards tick failed: java.lang.IllegalStateException: boom")
    }
  }

  "a repository write that throws" should "be logged at ERROR with what it was, and come back as a failed outcome" in {
    val logger = play.api.Logger("services.movies.CommonErrorLogsSpec.write")
    var outcome: Either[WriteOutcome, Unit] = Right(())
    val lines = errors(logger.logger.getName) {
      outcome = RepositoryWrite.tried("movies", "upsert", "upsert of film-1", RepositoryWriteMetrics.noop, logger)(throw boom)
    }
    thePoint {
      (lines, outcome.left.map(_.getClass.getSimpleName)) shouldBe (Seq("upsert of film-1 failed: boom"), Left("Failed"))
    }
  }

  "a write under a venue outside the country's roster" should "be refused and logged at ERROR naming the venue" in {
    val roster = VenueRoster.Only(Set("Helios"))
    var admitted = true
    val lines = errors(classOf[VenueRoster].getName) {
      admitted = roster.admitsWrite("movies", FilmId("film-1"), s"Elsewhere${CinemaShowing.Separator}title")
    }
    thePoint {
      (admitted, lines) shouldBe (false, Seq("[movies] refused to write film-1 under venue(s) outside this country's roster: Elsewhere"))
    }
  }

  "an uptime listener that throws" should "be logged at ERROR with the service, and the others still hear" in {
    val monitor = new services.UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    var told    = 0
    monitor.addListener((_, _) => throw boom)
    monitor.addListener((_, _) => told += 1)
    val lines = errors(classOf[services.UptimeMonitor].getName)(monitor.recordSuccess("TMDB"))
    thePoint {
      (told, lines) shouldBe (1, Seq("Uptime listener failed on TMDB's bucket: boom"))
    }
  }
}
