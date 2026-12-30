package integration


import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.MongoReadModelRepository

import scala.jdk.CollectionConverters.*

/** A card's screenings go to Mongo as one write: a wide US release has one document per venue, and
 *  an awaited `replaceOne` each was most of a country's first projection. */
class ReadModelScreeningsBulkWriteIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  "upsertScreenings" should "write a card's screenings in one round trip, each replacing its own document" in
    withCommandNames("readmodel-bulk-screenings") { (db, commands) =>
    val rm = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
    def screening(i: Int, cinema: String) =
      services.readmodel.BareScreening.of(s"film|venue-$i", "film", cinema)
    try {
      rm.upsertScreenings((1 to 3).map(screening(_, "Before")))
      commands.clear()
      rm.upsertScreenings((1 to 40).map(screening(_, "After")))
      commands.asScala.count(_ == "update") shouldBe 1
      rm.findAllScreenings().map(s => s._id.value -> s.cinema).toMap shouldBe (1 to 40).map(i => s"film|venue-$i" -> "After").toMap
    } finally rm.close()
  }

  "deleteScreenings" should "delete a card's rows in one round trip, leaving every other row" in
    withCommandNames("readmodel-bulk-screening-deletes") { (db, commands) =>
    val rm = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
    def screening(i: Int) = services.readmodel.BareScreening.of(s"film|venue-$i", "film", "Kino")
    try {
      rm.upsertScreenings((1 to 5).map(screening))
      commands.clear()
      rm.deleteScreenings((1 to 4).map(screening(_)._id))
      commands.asScala.count(_ == "delete") shouldBe 1
      rm.findAllScreenings().map(_._id.value) shouldBe Seq("film|venue-5")
    } finally rm.close()
  }
}
