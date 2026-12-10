package integration

import tools.SpecTimeouts

import models.{CityScreening, CitySlug, ScreeningId}
import org.mongodb.scala.SingleObservableFuture
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.MongoReadModelRepository

import scala.concurrent.Await
import scala.jdk.CollectionConverters._

/** A card's screenings go to Mongo as one write: a wide US release has one document per venue, and
 *  an awaited `replaceOne` each was most of a country's first projection. */
class ReadModelScreeningsBulkWriteIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  "upsertScreenings" should "write a card's screenings in one round trip, each replacing its own document" in {
    val commands = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    val client = tools.ListeningMongo.client(mongoTarget, tools.ListeningMongo.onStarted(event => { commands.add(event.getCommandName); () }))
    val db = client.getDatabase(tools.IntegrationCorpusDatabase.named(mongoTarget, "readmodel-bulk-screenings"))
    val rm = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
    def screening(i: Int, cinema: String) =
      CityScreening(_id = ScreeningId(s"film|venue-$i"), filmId = models.CardId("film"), city = CitySlug("poznan"), cinema = cinema, filmUrl = None, showtimes = Nil)
    try {
      rm.upsertScreenings((1 to 3).map(screening(_, "Before")))
      commands.clear()
      rm.upsertScreenings((1 to 40).map(screening(_, "After")))
      commands.asScala.count(_ == "update") shouldBe 1
      rm.findAllScreenings().map(s => s._id.value -> s.cinema).toMap shouldBe (1 to 40).map(i => s"film|venue-$i" -> "After").toMap
    } finally { rm.close(); Await.result(db.drop().toFuture(), SpecTimeouts.Io); client.close() }
  }
}
