package services

import org.mongodb.scala.{Document, MongoClient}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{Eventually, TickRun}

/** `ServiceTags` over a Mongo that cannot be reached (port 1 refuses; the short selection timeout keeps each op to ~200 ms):
 *  a tag whose write failed is taken back, so the next call writes it again, and a load that failed says it is incomplete. */
class ServiceTagsUnreachableSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val client     = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private val collection = client.getDatabase("unreachable").getCollection[Document](ServiceTags.Collection)

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  "a tag whose write failed" should "be taken back, so the same tags are written again" in {
    val tags = new ServiceTags(Some(collection))

    tags.tagService("Kino Rialto", Set("custom:RialtoClient")) shouldBe true
    Eventually.eventually(tags.snapshot() shouldBe Map.empty)

    tags.tagService("Kino Rialto", Set("custom:RialtoClient")) shouldBe true
  }

  "a load that cannot read" should "answer incomplete, not complete" in {
    new ServiceTags(None).load(collection) shouldBe TickRun.Incomplete
  }
}
