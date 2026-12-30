package integration

import org.mongodb.scala.model.{CreateCollectionOptions, ValidationOptions}
import org.mongodb.scala.{Document, MongoDatabase, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.MongoReadModelRepository
import tools.{IsolatedMongoDatabase, LogCapture, SpecTimeouts}

import scala.concurrent.Await

/** The read model repository's ERROR lines against a real mongod: each is one an operator acts on (infra's
 *  `WorkerErrorLogRate` / `WebErrorLogRate`), so its text -- the operation, the document id, the server's reason -- is asserted
 *  from the failure the server or the codec really produced. */
class ReadModelErrorLogsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val loggerName = classOf[MongoReadModelRepository].getName
  private def repository(db: MongoDatabase) = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)

  private def film(id: String) = services.readmodel.BareResolvedMovie.of(id, title = id)

  "a full scan over a document the codec cannot decode" should "log the skip at ERROR, naming the collection scan and the document" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "readmodel-undecodable-log") { db =>
      val rm = repository(db)
      Await.result(db.getCollection[Document](MongoReadModelRepository.MoviesCollection)
        .insertOne(Document("_id" -> "__malformed__", "ratings" -> "not a ratings document")).toFuture(), SpecTimeouts.Io)
      val lines = LogCapture.errorsThisThread(loggerName)(rm.findAllMovies())
      lines should have size 1
      lines.head should startWith ("ReadModelRepository.findAllMovies: skipping undecodable document _id=__malformed__: ")
      rm.close()
    }

  "a write the server refuses" should "log the operation and the document at ERROR, and still throw" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "readmodel-write-log") { db =>
      // A validator no document passes: the replace is refused with DocumentValidationFailure.
      Await.result(db.createCollection(MongoReadModelRepository.MoviesCollection,
        CreateCollectionOptions().validationOptions(ValidationOptions().validator(Document("_id" -> Document("$exists" -> false))))).toFuture(), SpecTimeouts.Io)
      val rm = repository(db)
      val lines = LogCapture.errorsThisThread(loggerName) {
        intercept[Exception](rm.upsertMovie(film("film-refused")))
      }
      lines should have size 1
      lines.head should startWith ("ReadModelRepository.upsertMovie(film-refused) failed: ")
      lines.head should include ("Document failed validation")
      rm.close()
    }

  // The change-stream callbacks run the caller's apply; one that throws must be said at ERROR, naming the stream, and never end the stream.
  "a change-stream apply that throws" should "log the upsert and the delete at ERROR, naming the collection" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "readmodel-apply-log") { db =>
      val rm = repository(db)
      // From a checkpoint taken first, so the writes below are in the stream however late its cursor opens.
      val checkpoint   = rm.streamCheckpoint().required
      val subscription = rm.watchMovies(_ => throw new IllegalStateException("upsert boom"), _ => throw new IllegalStateException("delete boom"), Some(checkpoint)).get
      try {
        val lines = LogCapture.errorsAwaiting(loggerName, count = 2) {
          rm.upsertMovie(film("film-applied"))
          rm.deleteMovie(models.CardId("film-applied"))
        }
        lines.sorted shouldBe Seq(
          s"${MongoReadModelRepository.MoviesCollection} delete-apply failed: delete boom",
          s"${MongoReadModelRepository.MoviesCollection} upsert-apply failed: upsert boom")
      } finally { subscription.close(); rm.close() }
    }
}
