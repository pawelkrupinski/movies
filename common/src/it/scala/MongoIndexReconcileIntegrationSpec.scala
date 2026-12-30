package tools

import org.mongodb.scala.model.{IndexOptions, Indexes}
import org.mongodb.scala.{Document, MongoDatabase, ObservableFuture, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Await

/** What [[MongoIndex.ensure]] makes of an index already in the way of the wanted one, against a real mongod: each
 *  conflict `createIndex` answers (85, 86) settled the one way it can be without ever dropping the old index. */
class MongoIndexReconcileIntegrationSpec extends AnyFlatSpec with Matchers with IntegrationMongoSuite {

  private val Collection = "reconciled"

  private def withDatabase(suite: String)(body: MongoDatabase => Unit): Unit =
    IntegrationCorpusDatabase.withDatabase(mongoTarget, suite)(body)

  private def existing(db: MongoDatabase, keys: org.bson.conversions.Bson, options: IndexOptions): Unit = {
    Await.result(db.getCollection[Document](Collection).createIndex(keys, options).toFuture(), SpecTimeouts.Io)
    ()
  }

  private def indexes(db: MongoDatabase): Seq[(String, Boolean)] =
    Await.result(db.getCollection[Document](Collection).listIndexes().toFuture(), SpecTimeouts.Io)
      .map(index => index("name").asString.getValue -> index.get("unique").exists(_.asBoolean.getValue))
      .filterNot(_._1 == "_id_").sortBy(_._1)

  private def ensure(db: MongoDatabase, options: IndexOptions): MongoIndex.Outcome =
    MongoIndex.ensure(db, Collection, Indexes.ascending("a"), options, "reconcile-spec", _ => ())

  "an index of the same spec under another name" should "be the wanted one, present" in withDatabase("index-same-spec") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().name("custom"))
    ensure(db, IndexOptions()) shouldBe MongoIndex.Outcome.Present
    indexes(db) shouldBe Seq("custom" -> false)
  }

  "an index of the wanted name on other keys" should "be left as it is, the wanted one not in place" in withDatabase("index-other-keys") { db =>
    existing(db, Indexes.ascending("b"), IndexOptions().name("a_1"))
    ensure(db, IndexOptions()) shouldBe MongoIndex.Outcome.NotInPlace("an index named `a_1` exists on other keys")
    indexes(db) shouldBe Seq("a_1" -> false)
  }

  "a plain index differing in more than uniqueness" should "be kept, the wanted one not in place" in withDatabase("index-differs") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    ensure(db, IndexOptions().unique(true).sparse(true)) match {
      case MongoIndex.Outcome.NotInPlace(reason) => reason should include("differs in more than uniqueness")
      case other                                 => fail(s"converted what it cannot: $other")
    }
    indexes(db) shouldBe Seq("a_1" -> false)
  }

  "a unique index where a plain one is wanted" should "be kept unique, the wanted one not in place" in withDatabase("index-unique-kept") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().unique(true))
    ensure(db, IndexOptions()) match {
      case MongoIndex.Outcome.NotInPlace(reason) => reason should include("is unique and a plain one is wanted")
      case other                                 => fail(s"settled what it cannot: $other")
    }
    indexes(db) shouldBe Seq("a_1" -> true)
  }

  "a plain index where a unique one is wanted" should "be converted in place" in withDatabase("index-to-unique") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    ensure(db, IndexOptions().unique(true)) shouldBe MongoIndex.Outcome.ConvertedToUnique
    indexes(db) shouldBe Seq("a_1" -> true)
  }

  // The ERROR lines of `MongoIndex` are the ones infra's WorkerErrorLogRate / WebErrorLogRate page on: an operator must rebuild the
  // index by hand, so each refusal's text (which names the index, the namespace and the reason) is asserted, from the real server's answer.
  private def errorsOf(ensured: => MongoIndex.Outcome): Seq[String] =
    LogCapture.errorsThisThread("tools.MongoIndex") { val _ = ensured }

  "an index of the wanted name on other keys" should "be logged at ERROR, naming the wanted index" in withDatabase("index-other-keys-log") { db =>
    existing(db, Indexes.ascending("b"), IndexOptions().name("a_1"))
    val lines = errorsOf(ensure(db, IndexOptions()))
    lines shouldBe Seq(s"reconcile-spec: cannot build `a_1` {\"a\": 1} on ${db.name}.$Collection — an index named `a_1` exists on other keys; it is left as it is.")
  }

  "a plain index differing in more than uniqueness" should "be logged at ERROR, telling the operator to rebuild it" in withDatabase("index-differs-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().sparse(true))
    val lines = errorsOf(ensure(db, IndexOptions().unique(true)))
    lines should have size 1
    lines.head should startWith (s"reconcile-spec: cannot build `a_1` on ${db.name}.$Collection in place — the existing index ")
    lines.head should endWith ("differs in more than uniqueness; the old index is kept. Rebuild it by hand.")
  }

  "a unique index where a plain one is wanted" should "be logged at ERROR, the unique index kept" in withDatabase("index-unique-kept-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().unique(true))
    val lines = errorsOf(ensure(db, IndexOptions()))
    lines should have size 1
    lines.head should startWith (s"reconcile-spec: cannot build `a_1` on ${db.name}.$Collection — the existing index ")
    lines.head should endWith ("is unique and a plain one is wanted; the unique index is kept.")
  }

  "a plain index over duplicate keys where a unique one is wanted" should "be logged at ERROR, naming the duplicates and that the plain index is kept" in
    withDatabase("index-duplicates-log") { db =>
      val rows = db.getCollection[Document](Collection)
      Await.result(rows.insertMany(Seq(Document("a" -> "dup"), Document("a" -> "dup"), Document("a" -> "other"))).toFuture(), SpecTimeouts.Io)
      existing(db, Indexes.ascending("a"), IndexOptions())
      val lines = errorsOf(ensure(db, IndexOptions().unique(true)))
      lines shouldBe Seq(s"reconcile-spec: cannot make `a_1` on ${db.name}.$Collection unique — 1 key value(s) are held by 2 documents. " +
        "The non-unique index is kept; remove the duplicates and the next boot converts it.")
    }

  "an index the server refuses for a reason other than a conflict" should "be logged at ERROR with the server's message" in withDatabase("index-refused-log") { db =>
    val lines = errorsOf(ensure(db, IndexOptions().expireAfter(-1L, java.util.concurrent.TimeUnit.SECONDS)))
    lines should have size 1
    lines.head should startWith (s"reconcile-spec: index on ${db.name}.$Collection {\"a\": 1} could not be created: ")
  }
}
