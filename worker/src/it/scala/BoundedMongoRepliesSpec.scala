package services.movies


import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.MongoIdentityModelStore

import scala.jdk.CollectionConverters._

/**
 * A find read to completion with `toFuture()` asks the server for batchSize = Int.MaxValue, so each
 * reply fills to Mongo's 16 MB cap and the driver keeps a buffer that size pooled (32 MB of idle
 * pooled read buffers in worker-uk's live heap, 2026-09-29). The largest documents came from the
 * identity model's families (identity_model_families replies to 16 MB at every take-up), and from the
 * observation store's scan until that store was removed (2026-09-30). Each must ask for a
 * batch sized to its documents.
 */
class BoundedMongoRepliesSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private def batchOf(cmd: org.bson.BsonDocument): Int =
    Option(cmd.get("batchSize")).map(_.asNumber.intValue).getOrElse(Int.MaxValue)

  "the identity model's families read" should "ask for replies sized to family documents" in withFinds("bounded-families") { (db, finds) =>
    new MongoIdentityModelStore(db).families() shouldBe empty
    finds.asScala.toSeq should not be empty
    finds.asScala.toSeq.foreach(cmd => withClue(s"$cmd ")(batchOf(cmd) should (be > 0 and be <= tools.MongoReplies.Families)))
  }
}
