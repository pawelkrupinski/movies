package tools

import java.time.{Duration, Instant}

import scala.concurrent.duration.*

import org.bson.{BsonDateTime, BsonDocument, BsonInt32, BsonInt64, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the in-memory documents do that a Mongo server does on its own -- expire by a TTL, order `_id`s -- here on the
 *  injected clock ([[KeyedStoreContractSpec]] holds the behaviour both implementations share). */
class InMemoryStoreDocumentsSpec extends AnyFlatSpec with Matchers {

  private val t0 = Instant.parse("2026-11-26T12:00:00Z")
  private def stamped(id: String, at: Instant) =
    new BsonDocument("_id", new BsonString(id)).append("at", new BsonDateTime(at.toEpochMilli))

  "InMemoryStoreDocuments with an expiry" should "delete a document once the clock reads past its stamp plus the expiry" in {
    val clock     = new MutableClock(t0)
    val documents = InMemoryStoreDocuments.expiring(DocumentExpiry("at", 1.hour), clock)
    documents.replace(Seq(stamped("old", t0.minusSeconds(1800)), stamped("new", t0)))
    documents.replace(Seq(new BsonDocument("_id", new BsonString("unstamped"))))
    clock.advance(Duration.ofMinutes(29))
    documents.find(Seq("old", "new").map(BsonString(_))).map(_.getString("_id").getValue) shouldBe Seq("old", "new")
    clock.advance(Duration.ofMinutes(1))
    documents.find(Seq("old", "new").map(BsonString(_))).map(_.getString("_id").getValue) shouldBe Seq("new")
    clock.advance(Duration.ofHours(10))
    var ids = Seq.empty[String]
    documents.scan(page => ids ++= page.map(_.getString("_id").getValue)) shouldBe ScanOutcome.Complete
    ids shouldBe Seq("unstamped")
  }

  it should "free an expired key for a new insert, as Mongo's monitor does" in {
    val clock     = new MutableClock(t0)
    val documents = InMemoryStoreDocuments.expiring(DocumentExpiry("at", 1.minute), clock)
    documents.insert(stamped("claim", t0)) shouldBe true
    documents.insert(stamped("claim", t0)) shouldBe false
    clock.advance(Duration.ofMinutes(1))
    documents.insert(stamped("claim", clock.instant())) shouldBe true
  }

  "InMemoryStoreDocuments' _id order" should "be Mongo's: numbers by value whatever their type, before strings by UTF-8 bytes" in {
    val ids = Seq(new BsonString("b"), new BsonInt64(10), new BsonString("ﬁ"), new BsonInt32(-3), new BsonString("😀"),
      new BsonString("a"), new BsonInt32(2))
    ids.sortWith((a, b) => InMemoryStoreDocuments.IdOrder.compare(a, b) < 0) shouldBe
      Seq(new BsonInt32(-3), new BsonInt32(2), new BsonInt64(10), new BsonString("a"), new BsonString("b"), new BsonString("ﬁ"),
        new BsonString("😀"))
  }

  "InMemoryStoreDocuments" should "refuse a document with no _id, saying so" in {
    the[IllegalArgumentException] thrownBy new InMemoryStoreDocuments().replace(Seq(new BsonDocument("x", new BsonInt32(1)))) should
      have message "a stored document needs an _id"
  }

  it should "make a counter's, a floor's and a list's document with its own _id" in {
    val documents = new InMemoryStoreDocuments()
    val id        = new BsonString("fresh")
    documents.increment(id, "n", 1, None)
    documents.raise(new BsonString("raised"), "n", 5)
    documents.append(new BsonString("listed"), "l", new BsonInt32(1), 3)
    documents.find(Seq(id, new BsonString("raised"), new BsonString("listed"))).map(_.get("_id")) shouldBe
      Seq(id, new BsonString("raised"), new BsonString("listed"))
  }

  it should "stop a ceiling at a counter raised past it, and keep a number's type at a floor it already stands on" in {
    val documents = new InMemoryStoreDocuments()
    val id        = new BsonString("k")
    documents.raise(id, "n", 10)
    documents.increment(id, "n", 1, Some(4)) shouldBe None
    documents.replace(Seq(new BsonDocument("_id", new BsonString("int")).append("n", new BsonInt32(20))))
    documents.raise(new BsonString("int"), "n", 20)
    documents.find(Seq(new BsonString("int"))).head.get("n") shouldBe new BsonInt32(20)
    documents.raise(new BsonString("int"), "n", 21)
    documents.find(Seq(new BsonString("int"))).head.get("n") shouldBe new BsonInt64(21)
  }

  it should "leave a document already marked as it was marked, however the later edit would set it" in {
    val documents = new InMemoryStoreDocuments()
    documents.replace(Seq(new BsonDocument("_id", new BsonString("a"))))
    val ids = Seq(new BsonString("a"))
    documents.editAbsent("gone", IdSelection.Only(ids), DocumentEdit(Seq("gone" -> new BsonInt64(1)), Nil)) shouldBe 1
    documents.editAbsent("gone", IdSelection.Only(ids), DocumentEdit(Seq("gone" -> new BsonInt64(2)), Nil)) shouldBe 0
    documents.find(ids).head.get("gone") shouldBe new BsonInt64(1)
    documents.editAbsent("gone", IdSelection.AllBut(Nil), DocumentEdit(Seq("gone" -> new BsonInt64(3)), Nil)) shouldBe 0
    documents.editAbsent("gone", IdSelection.Only(Seq(new BsonString("never"))), DocumentEdit(Seq("gone" -> new BsonInt64(3)), Nil)) shouldBe 0
  }

  it should "sweep only the rows it holds a date for, and delete one only while its stamp is the one given" in {
    val documents = new InMemoryStoreDocuments()
    documents.replace(Seq(stamped("dated", t0), new BsonDocument("_id", new BsonString("undated"))))
    val sweep = documents.stamped("at")
    sweep.stampedBefore(t0.plusSeconds(1)) shouldBe Seq("dated" -> t0)
    sweep.deleteIfStill(Seq("undated" -> t0)) shouldBe 0
    sweep.deleteIfStill(Seq("dated" -> t0.plusSeconds(1))) shouldBe 0
    sweep.deleteIfStill(Seq("dated" -> t0)) shouldBe 1
    documents.find(Seq(new BsonString("dated"), new BsonString("undated"))).map(_.getString("_id").getValue) shouldBe Seq("undated")
  }

  "InMemoryStoreDocuments' _id order" should "put any other type after the strings" in {
    val ids = Seq(new org.bson.BsonBoolean(true), new BsonString("z"), new BsonInt32(1))
    ids.sortWith((a, b) => InMemoryStoreDocuments.IdOrder.compare(a, b) < 0) shouldBe Seq(new BsonInt32(1), new BsonString("z"), new org.bson.BsonBoolean(true))
  }

  it should "order two ids of another type by their extended JSON" in {
    val ids = Seq(new org.bson.BsonBoolean(true), new org.bson.BsonBoolean(false))
    ids.sortWith((a, b) => InMemoryStoreDocuments.IdOrder.compare(a, b) < 0) shouldBe ids.reverse
  }

  "StoreDocuments.Absent" should "hold nothing, and say every write was refused or dropped" in {
    val none = StoreDocuments.Absent
    val id   = new BsonString("a")
    none.find(Seq(id)) shouldBe Nil
    none.scan(_ => fail("a page")) shouldBe ScanOutcome.Complete
    none.insert(new BsonDocument("_id", id)) shouldBe false
    none.insertAll(Seq(new BsonDocument("_id", id))) shouldBe 0
    none.take(id) shouldBe None
    none.delete(Seq(id)) shouldBe 0
    none.increment(id, "n", 1, None) shouldBe None
    none.scanAbsent("m", _ => fail("a page")) shouldBe ScanOutcome.Complete
    none.editAbsent("m", IdSelection.Only(Seq(id)), DocumentEdit(Nil, Nil)) shouldBe 0
    none.stamped("at").stampedBefore(t0) shouldBe Nil
    none.replace(Seq(new BsonDocument("_id", id)))
    none.replaceDetached(new BsonDocument("_id", id))(_ => fail("a failure"))
    none.raise(id, "n", 1)
    none.append(id, "l", new BsonInt32(1), 2)
    none.find(Seq(id)) shouldBe Nil
  }
}
