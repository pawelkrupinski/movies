package tools

import java.time.Clock

import scala.jdk.CollectionConverters.*
import scala.concurrent.{Await, Future}

import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.documentToUntypedDocument
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.DriverEquality.given

/**
 * ONE behaviour suite for [[KeyedStore]], run over every [[StoreDocuments]] a subclass names: the in-memory documents in
 * common's own spec, and those with Mongo's in the worker's integration spec -- so what the migrated stores' specs say of
 * the in-memory one holds for production. Keyed by text and by number, as the stores are. Compiled into common's tests
 * too (`sharedTestDoubles`), as the integration spec lives where Mongo does.
 */
abstract class KeyedStoreContract extends AnyFlatSpec with Matchers {

  /** The documents each implementation keeps, with an expiry or without. */
  protected def implementations: Seq[(String, Option[DocumentExpiry] => StoreDocuments)]

  /** The document held under the text `_id` `key`; the test fails when there is none. */
  private def heldBy(docs: StoreDocuments, key: String): org.bson.BsonDocument =
    docs.find(Seq(new org.bson.BsonString(key))).headOption.getOrElse(fail(s"no document is held under $key"))

  /** The clock the rows are stamped from and the in-memory expiry reads. */
  protected def clock: Clock

  private val codec = new DocCodec[String] {
    def encode(note: String): Document              = Document("note" -> note)
    def decode(document: Document): Option[String] = document.get("note").filter(_.isString).map(_.asString.getValue)
  }

  private final case class Stamped(at: Option[java.time.Instant], note: String)
  private val stamped = new DocCodec[Stamped] {
    def encode(row: Stamped): Document = Document("note" -> row.note) ++ row.at.fold(Document())(at => Document("at" -> java.util.Date.from(at)))
    def decode(d: Document): Option[Stamped] = Option(d.getString("note")).map(Stamped(Option(d.getDate("at")).map(_.toInstant), _))
    override def stampField: Option[String] = Some("at")
  }

  implementations.foreach { case (name, documents) =>
    def text()   = new KeyedStore(documents(None), KeyCodec.Text, codec)
    def number() = new KeyedStore(documents(None), KeyCodec.Number, codec)

    s"[$name]" should "answer a put value by its key, the last put winning, and nothing for another" in {
      val store = text()
      store.put("a", "first"); store.put("a", "second")
      val _ = store.get("a") shouldBe Some("second")
      store.get("b") shouldBe None
    }

    it should "answer only the written keys of a lookup" in {
      val store = number()
      store.put(1L, "one"); store.put(2L, "two")
      val _ = store.getAll(Seq(1L, 2L, 3L, 1L)) shouldBe Map(1L -> "one", 2L -> "two")
      store.getAll(Nil) shouldBe empty
    }

    it should "scan every row in _id order, across more than one page, numbers by value" in {
      val store = number()
      val keys  = (0L until 2100L).map(_ * 7 - 50)
      store.putAll(scala.util.Random(1).shuffle(keys).map(_ -> "x"))
      val seen = Seq.newBuilder[Long]
      val _ = store.scan(page => seen ++= page.map(_._1)) shouldBe ScanOutcome.Complete
      seen.result() shouldBe keys
    }

    it should "skip a document that does not decode, never failing the read" in {
      val docs  = documents(None)
      val store = new KeyedStore(docs, KeyCodec.Text, codec)
      store.put("good", "kept")
      docs.replace(Seq(new org.bson.BsonDocument("_id", new org.bson.BsonString("bad")).append("note", new org.bson.BsonInt32(3))))
      docs.replace(Seq(new org.bson.BsonDocument("_id", new org.bson.BsonInt32(9)).append("note", new org.bson.BsonString("number key"))))
      val _ = store.all() shouldBe Seq("good" -> "kept")
      store.get("bad") shouldBe None
    }

    it should "delete one key, and many, saying how many were held" in {
      val store = text()
      store.putAll(Seq("a" -> "a", "b" -> "b", "c" -> "c"))
      val _ = store.delete("a") shouldBe true
      val _ = store.delete("never") shouldBe false
      val _ = store.deleteAll(Seq("b", "c", "never")) shouldBe 2
      val _ = store.deleteAll(Nil) shouldBe 0
      store.all() shouldBe empty
    }

    it should "insert a key once, refusing it while it is held, and take it once" in {
      val store = text()
      val _ = store.insert("code", "first") shouldBe true
      val _ = store.insert("code", "second") shouldBe false
      val _ = store.get("code") shouldBe Some("first")
      val _ = store.take("code") shouldBe Some("first")
      val _ = store.take("code") shouldBe None
      store.insert("code", "again") shouldBe true
    }

    it should "grant one of many racing inserts and takes of a key" in {
      val store = text()
      def race[A](body: => A) =
        Await.result(Future.sequence((1 to 8).map(_ => DedicatedThreads.future(body)))(using implicitly, DedicatedThreads), SpecTimeouts.Io)
      val _ = race(store.insert("raced", "x")).count(identity) shouldBe 1
      race(store.take("raced")).flatten shouldBe Seq("x")
    }

    it should "raise a counter from 0, keep the value beside it, and stop at a ceiling" in {
      val store = text()
      store.put("day", "note")
      val _ = store.counted("day", "used") shouldBe 0
      val _ = store.increment("day", "used") shouldBe Some(1L)
      val _ = store.increment("day", "used", by = 2) shouldBe Some(3L)
      val _ = store.increment("day", "used", below = Some(4)) shouldBe Some(4L)
      val _ = store.increment("day", "used", below = Some(4)) shouldBe None
      val _ = store.counted("day", "used") shouldBe 4
      val _ = store.get("day") shouldBe Some("note")
      val _ = store.increment("fresh", "used", below = Some(1)) shouldBe Some(1L)
      store.increment("fresh", "used", below = Some(1)) shouldBe None
    }

    it should "record a detached put" in {
      val store = text()
      store.putDetached("a", "a")(e => fail(e))
      Eventually.eventually(store.get("a") shouldBe Some("a"))
    }

    it should "sweep the rows stamped before a cutoff, keeping one written again since and one never stamped" in {
      val store = new KeyedStore(documents(None), KeyCodec.Text, stamped)
      val t0    = clock.instant()
      store.put("old", Stamped(Some(t0.minusSeconds(3600)), "old"))
      store.put("again", Stamped(Some(t0.minusSeconds(3600)), "again"))
      store.put("new", Stamped(Some(t0), "new"))
      store.put("unstamped", Stamped(None, "unstamped"))
      val stale = store.retention.stampedBefore(t0.minusSeconds(60))
      val _ = stale.map(_._1).toSet shouldBe Set("old", "again")
      store.put("again", Stamped(Some(t0), "again"))
      val _ = store.retention.deleteIfStill(stale) shouldBe 1
      val _ = store.all().map(_._1).toSet shouldBe Set("again", "new", "unstamped")
      text().retention.stampedBefore(t0) shouldBe empty   // a codec with no stamp field: unswept
    }

    it should "raise a field to a floor, never lowering it, making the document when there is none" in {
      val docs  = documents(None)
      val store = new KeyedStore(docs, KeyCodec.Text, codec)
      store.put("day", "note")
      store.raise("day", "used", 10)
      val _ = store.counted("day", "used") shouldBe 10
      store.raise("day", "used", 4)
      val _ = store.counted("day", "used") shouldBe 10
      val _ = store.increment("day", "used") shouldBe Some(11L)
      store.raise("day", "used", 11)
      val _ = store.counted("day", "used") shouldBe 11
      val _ = store.get("day") shouldBe Some("note")
      store.raise("fresh", "used", 3)
      val _ = store.counted("fresh", "used") shouldBe 3
      docs.replace(Seq(new org.bson.BsonDocument("_id", new org.bson.BsonString("int32")).append("used", new org.bson.BsonInt32(20))))
      store.raise("int32", "used", 15)
      heldBy(docs, "int32").get("used") shouldBe new org.bson.BsonInt32(20)  // untouched, its type too
    }

    it should "leave the higher of many racing raises, never their sum" in {
      val store = text()
      val _ = Await.result(Future.sequence((1 to 20).map(n => DedicatedThreads.future(store.raise("budget", "used", n.toLong))))(
        using implicitly, DedicatedThreads), SpecTimeouts.Io)
      store.counted("budget", "used") shouldBe 20
    }

    it should "count every one of many racing increments, and none past the ceiling" in {
      val store = text()
      val raised = Await.result(Future.sequence((1 to 20).map(_ => DedicatedThreads.future(store.increment("budget", "used", below = Some(15)))))(
        using implicitly, DedicatedThreads), SpecTimeouts.Io)
      val _ = raised.flatten.sorted shouldBe (1L to 15L)
      store.counted("budget", "used") shouldBe 15
    }

    it should "append to a key's array, beginning it, keeping the last few, and leave the key's other fields alone" in {
      val docs  = documents(None)
      val store = new KeyedStore(docs, KeyCodec.Text, codec)
      store.put("log", "note")
      (1 to 5).foreach(n => store.append("log", "entries", new org.bson.BsonInt32(n), keep = 3))
      store.append("other", "entries", new org.bson.BsonInt32(9), keep = 3)
      val _ = store.get("log") shouldBe Some("note")
      def entries(key: String) = heldBy(docs, key).getArray("entries").getValues.asScala.map(_.asInt32.getValue).toSeq
      val _ = entries("log") shouldBe Seq(3, 4, 5)
      entries("other") shouldBe Seq(9)
    }

    it should "mark rows instead of deleting them: the live ones read alone, an edit reaching only live rows, dotted unsets too" in {
      val docs  = documents(None)
      val store = new KeyedStore(docs, KeyCodec.Text, codec)
      store.putAll(Seq("a" -> "a", "b" -> "b", "c" -> "c"))
      docs.replace(Seq(new org.bson.BsonDocument("_id", new org.bson.BsonString("other")).append("note", new org.bson.BsonString("marker"))
        .append("sub", new org.bson.BsonDocument("days", new org.bson.BsonInt32(1)).append("name", new org.bson.BsonString("kept")))))
      val edit = tools.DocumentEdit(Seq("gone" -> new org.bson.BsonInt64(7)), Seq("sub.days"))
      val _ = store.mark(Seq("a", "never"), "gone", edit) shouldBe 1
      val _ = store.mark(Seq("a"), "gone", edit) shouldBe 0                       // already marked: not live
      val _ = store.unmarked("gone").map(_._1) shouldBe Seq("b", "c", "other")
      val _ = store.markAllBut(Seq("b"), "gone", edit, Seq(new org.bson.BsonString("other"))) shouldBe 1
      val _ = store.unmarked("gone").map(_._1) shouldBe Seq("b", "other")
      val _ = store.all().map(_._1) shouldBe Seq("a", "b", "c", "other")        // nothing was deleted
      val _ = store.mark(Seq("other"), "gone", edit) shouldBe 1
      val sub = heldBy(docs, "other").getDocument("sub")
      val _ = sub.containsKey("days") shouldBe false
      val _ = sub.getString("name").getValue shouldBe "kept"
      store.mark(Nil, "gone", edit) shouldBe 0
    }

    it should "land every one of many racing appends within the cap" in {
      val docs  = documents(None)
      val store = new KeyedStore(docs, KeyCodec.Text, codec)
      val _ = Await.result(Future.sequence((1 to 20).map(n => DedicatedThreads.future(store.append("raced", "entries", new org.bson.BsonInt32(n), keep = 50))))(
        using implicitly, DedicatedThreads), SpecTimeouts.Io)
      heldBy(docs, "raced").getArray("entries").getValues.asScala.map(_.asInt32.getValue).sorted.toSeq shouldBe (1 to 20)
    }
  }
}
