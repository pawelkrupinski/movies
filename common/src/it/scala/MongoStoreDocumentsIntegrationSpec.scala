package tools

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import org.bson.{BsonDocument, BsonString}
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.model.{IndexOptions, Indexes}
import org.mongodb.scala.{ObservableFuture, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What `KeyedStoreContractSpec` does not reach of the Mongo-backed documents: the indexes a store makes, a detached write that
 *  fails, and the paged scan of plain documents. */
class MongoStoreDocumentsIntegrationSpec extends AnyFlatSpec with Matchers with IsolatedDatabaseSuite {

  protected def databasePurpose: String = "store-documents"

  private def doc(id: String, fields: (String, String)*): BsonDocument = {
    val made = new BsonDocument("_id", new BsonString(id))
    fields.foreach((name, value) => made.put(name, new BsonString(value)))
    made
  }

  "A store given no options" should "read back what it replaced, under the default timeout and no hook before an insert" in {
    val store = MongoStoreDocuments.of(isolated.freshCollection("defaults"))

    store.replace(Seq(doc("a", "n" -> "1")))
    store.insertAll(Seq(doc("b"))) shouldBe 1

    store.find(Seq(new BsonString("a"))) shouldBe Seq(doc("a", "n" -> "1"))
  }

  "A store with an expiry whose index the server refuses" should "say so at ERROR, and still work without the index" in {
    val collection = isolated.freshCollection("ttl-clash")
    await(collection.createIndex(Indexes.ascending("at"), IndexOptions().expireAfter(7200L, TimeUnit.SECONDS)).toFuture())

    val lines = LogCapture.errorsAwaiting("tools.MongoStoreDocuments", count = 1) {
      MongoStoreDocuments.of(collection, Some(DocumentExpiry("at", 1.hour)))
    }

    lines should have size 1
    lines.head should startWith (s"${collection.namespace.getCollectionName} TTL index not created: ")
  }

  "insertAll of nothing" should "write nothing, and createIndex twice make the one index" in {
    val collection = isolated.freshCollection("plain-index")
    val store      = MongoStoreDocuments.of(collection)

    store.insertAll(Nil) shouldBe 0
    store.createIndex(Indexes.ascending("email"))
    store.createIndex(Indexes.ascending("email"))

    val names = await(collection.listIndexes[Document]().toFuture()).map(_("name").asString.getValue)
    names should contain ("email_1")
  }

  "createUniqueIndex" should "refuse a second document with the same key and let the rest of a batch land" in {
    val store = MongoStoreDocuments.of(isolated.freshCollection("unique"))
    store.createUniqueIndex(Indexes.ascending("email"))

    store.insertAll(Seq(doc("a", "email" -> "x"), doc("b", "email" -> "x"), doc("c", "email" -> "y"))) shouldBe 2

    store.find(Seq("a", "b", "c").map(new BsonString(_))).map(_.getString("_id").getValue).toSet shouldBe Set("a", "c")
  }

  "A detached replace the server refuses" should "hand the failure to its caller" in {
    val store = MongoStoreDocuments.of(isolated.freshCollection("detached"))
    store.createUniqueIndex(Indexes.ascending("email"))
    store.replace(Seq(doc("a", "email" -> "x")))

    val failure = new AtomicReference[Throwable]
    val failed  = new CountDownLatch(1)
    store.replaceDetached(doc("b", "email" -> "x"))(error => { failure.set(error); failed.countDown() })

    failed.await(SpecTimeouts.Io.toSeconds, TimeUnit.SECONDS) shouldBe true
    failure.get shouldBe a[com.mongodb.MongoWriteException]
  }

  "scanDocuments" should "read every document of a collection in _id order, from the first page on" in {
    val collection = isolated.freshCollection("scanned")
    await(collection.insertMany(Seq("c", "a", "b").map(id => Document("_id" -> id))).toFuture())

    val seen = Vector.newBuilder[String]
    val outcome = MongoStoreDocuments.scanDocuments(collection, "scanned")(_.foreach(d => seen += d("_id").asString.getValue))

    outcome shouldBe ScanOutcome.complete
    seen.result() shouldBe Vector("a", "b", "c")
  }

  "documentsAfter" should "read the documents past a given _id, and every one when none is given" in {
    val collection = isolated.freshCollection("after")
    await(collection.insertMany(Seq("a", "b", "c").map(id => Document("_id" -> id))).toFuture())

    MongoStoreDocuments.documentsAfter(collection, SpecTimeouts.Io)(Some("a"), 10).map(_("_id").asString.getValue) shouldBe Seq("b", "c")
    MongoStoreDocuments.documentsAfter(collection, SpecTimeouts.Io)(None, 2).map(_("_id").asString.getValue) shouldBe Seq("a", "b")
  }
}
