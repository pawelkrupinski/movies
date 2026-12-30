package integration

import models.Cinema
import org.mongodb.scala.{Document, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.MongoScrapeArchiveRepository
import tools.{IsolatedMongoDatabase, LogCapture, SpecTimeouts}

import scala.concurrent.Await
import scala.concurrent.duration.DurationInt

/** The scrape archive's ERROR lines against a real mongod, from a row its codec really refuses: each is one an operator
 *  acts on (infra's `WorkerErrorLogRate`), because an incomplete scan hands the identity projection a partial archive. */
class ScrapeArchiveErrorLogsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private def withRefusedRow(name: String)(body: MongoScrapeArchiveRepository => Unit): Unit =
    IsolatedMongoDatabase.withDatabase(mongoTarget, name) { db =>
      // The refused row is a venue's own id with a `scrapedAt` that is no date, so the lean and the stamp codecs both refuse it.
      val _ = Await.result(db.getCollection[Document]("cinema_scrapes").insertOne(Document("_id" -> Cinema.all.head.displayName, "scrapedAt" -> "not a date")).toFuture(), SpecTimeouts.Io)
      body(new MongoScrapeArchiveRepository(Some(db), scanBackoff = 1.millis))
    }

  "scan over a row its codec refuses" should "log the incomplete scan at ERROR, naming what was read" in
    withRefusedRow("archive-scan-log") { archive =>
      val lines = LogCapture.errorsThisThread(classOf[MongoScrapeArchiveRepository].getName) {
        archive.scan(_ => ()).isComplete shouldBe false
      }
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("ScrapeArchiveRepository.scan incomplete after retries — the rows read so far are a partial archive, not a smaller one")
    }

  "contentStamps over a row its codec refuses" should "log the incomplete read and the discarded rows at ERROR, and answer empty" in
    withRefusedRow("archive-stamps-log") { archive =>
      val lines = LogCapture.errorsThisThread(classOf[MongoScrapeArchiveRepository].getName) {
        archive.contentStamps() shouldBe empty
      }
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("ScrapeArchiveRepository.contentStamps incomplete after retries",
        "ScrapeArchiveRepository.contentStamps discarding 0 row(s) from an incomplete scan — returning empty so unfetched cinemas are never counted as barren")
    }
}
