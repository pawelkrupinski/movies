package services.scrapes

import models.Helios
import org.bson.BsonDocument
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** ERROR: a stored scrape row the codec refuses is read as absent until the next scrape replaces it; WorkerErrorLogRate counts the line. */
class ArchivedRowUndecodableErrorLogSpec extends AnyFlatSpec with Matchers {

  "decodedRow" should "log an undecodable row at ERROR and read it as absent" in {
    val repository = new MongoScrapeArchiveRepository(None)
    var row: Option[Any] = Some(())
    val errors = _root_.tools.LogCapture.errorsThisThread(classOf[MongoScrapeArchiveRepository].getName) {
      row = repository.decodedRow(Helios, BsonDocument.parse("""{"_id": "Helios", "films": "not an array"}"""))
    }
    row shouldBe None
    errors.size shouldBe 1
    errors.head should startWith(s"ScrapeArchiveRepository.find(${Helios.displayName}): undecodable row (")
    errors.head should endWith(") — read as absent, for the next scrape to replace")
  }
}
