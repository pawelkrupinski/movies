package integration

import models.{FilmId, SourceData}
import org.mongodb.scala.{Document, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{ChangeStreamDemand, MongoSlotsRepository}
import tools.{IsolatedMongoDatabase, LogCapture, SpecTimeouts}

import scala.concurrent.Await

/** The side collections' ERROR lines (`movie_slots`) against a real mongod: each is one an operator acts on (infra's
 *  `WorkerErrorLogRate`), asserted from the failure the codec or the apply really produced. */
class SideCollectionErrorLogsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  "a full scan of movie_slots over a row its codec refuses" should "log the failed keyset scan at ERROR, and answer a failed read" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "slots-scan-log") { db =>
      // One attempt and no wait: the page cannot decode however often it is retried.
      val slots = new MongoSlotsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System, paging = _root_.tools.MongoReplies.Paging(batchSize = 10, attempts = 1, backoffMillis = 1))
      Await.result(db.getCollection[Document]("movie_slots").insertOne(Document("_id" -> "__malformed__")).toFuture(), SpecTimeouts.Io)
      val lines = LogCapture.errorsThisThread(classOf[MongoSlotsRepository].getName) {
        slots.findAllChecked().isFailed shouldBe true
      }
      lines should have size 1
      lines.head should startWith ("SlotsRepository.findAll keyset scan failed after retries: CodecConfigurationException: StoredSlotDto __malformed__: ")
    }

  "a slots change whose apply throws" should "log the watch's onChange failure at ERROR, naming the film" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "slots-apply-log") { db =>
      val slots   = MongoMovieStores.slots(db)
      val applied = new java.util.concurrent.atomic.AtomicInteger(0)
      val lines   = LogCapture.errorsAwaiting(classOf[services.movies.SideCollectionWatch[?]].getName, count = 1) {
        val handle = slots.watchApplied((_, _) => { applied.incrementAndGet(); throw new IllegalStateException("apply boom") }, ChangeStreamDemand.unbounded).get
        try {
          // The cursor opens asynchronously, and a write before it opens is not seen: write until one is delivered.
          var pass = 0
          _root_.tools.Eventually.poll(SpecTimeouts.Settle.toMillis, pollMs = 1) {
            pass += 1
            val _ = slots.upsertSlot(FilmId(s"film-$pass"), "Cinema", SourceData(title = Some("T")), _root_.tools.SpecClock.PinnedInstant)
            _root_.tools.Eventually.poll(SpecTimeouts.Pace.toMillis, pollMs = 20)(applied.get > 0)
          } shouldBe true
        } finally handle.close()
      }
      lines.size should be >= 1
      lines.head should (include ("watch onChange(film-") and include ("failed: java.lang.IllegalStateException: apply boom"))
    }
}
