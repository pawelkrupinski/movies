package tools

import org.bson.{BsonDocument, BsonString}
import org.mongodb.scala.bson.collection.immutable.Document
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.lang.reflect.{InvocationHandler, Method, Proxy}
import scala.collection.mutable.ListBuffer

/** What [[KeyedStore]] asks of its documents, and what it never asks: nothing for no values, no keys, no marks. */
class KeyedStoreEdgesSpec extends AnyFlatSpec with Matchers {

  private val noted = new DocCodec[String] {
    def encode(value: String): Document            = Document("_id" -> "from the codec", "note" -> value)
    def decode(document: Document): Option[String] = document.get("note").filter(_.isString).map(_.asString.getValue)
  }

  /** A [[StoreDocuments]] answering every call with its type's empty value and keeping the names of the calls made. */
  private def recording(): (StoreDocuments, ListBuffer[String]) = {
    val calls = ListBuffer.empty[String]
    val handler: InvocationHandler = (_: AnyRef, method: Method, _: Array[AnyRef]) => {
      calls += method.getName
      method.getReturnType match {
        case t if t == classOf[Int]     => Int.box(0)
        case t if t == classOf[Boolean] => Boolean.box(false)
        case t if t == classOf[Seq[?]]  => Nil
        case t if t == classOf[Option[?]] => None
        case _                          => null
      }
    }
    (Proxy.newProxyInstance(getClass.getClassLoader, Array(classOf[StoreDocuments]), handler).asInstanceOf[StoreDocuments], calls)
  }

  "a store of nothing" should "make no write for no values, no keys to delete and no keys to mark" in {
    val (documents, calls) = recording()
    val store = KeyedStore.text(documents, noted)
    store.putAll(Nil)
    store.deleteAll(Nil) shouldBe 0
    store.mark(Nil, "gone", DocumentEdit(Nil, Nil)) shouldBe 0
    calls shouldBe empty
    store.putAll(Seq("a" -> "x"))
    store.deleteAll(Seq("a"))
    store.mark(Seq("a"), "gone", DocumentEdit(Nil, Nil))
    calls.toList shouldBe List("replace", "delete", "editAbsent")
  }

  "marking all but some keys" should "need no other ids to leave alone" in {
    val store = KeyedStore.text(new InMemoryStoreDocuments(), noted)
    store.put("kept", "x")
    store.put("gone", "y")

    store.markAllBut(Seq("kept"), "gone", DocumentEdit(Seq("gone" -> new org.bson.BsonBoolean(true)), Nil)) shouldBe 1
  }

  "a counter" should "be raised by one, with no ceiling, unless asked otherwise" in {
    val store = KeyedStore.text(new InMemoryStoreDocuments(), noted)

    store.increment("counted", "n") shouldBe Some(1L)
    store.increment("counted", "n") shouldBe Some(2L)
  }

  "a stored value" should "keep the key's _id, whatever _id its codec writes" in {
    val documents = new InMemoryStoreDocuments()
    val store     = KeyedStore.text(documents, noted)
    store.put("key", "x")
    documents.find(Seq(new BsonString("key"))).map(d => (d.getString("_id").getValue, d.getString("note").getValue)) shouldBe Seq(("key", "x"))
    documents.find(Seq(new BsonString("from the codec"))) shouldBe Nil
  }

  "a read that stopped short" should "throw, saying the keyed store read was incomplete, with the cause" in {
    val cause = new RuntimeException("cut")
    val broken = new StoreDocuments {
      def find(ids: Seq[org.bson.BsonValue]): Seq[BsonDocument] = Nil
      def scan(each: Seq[BsonDocument] => Unit): ScanOutcome = ScanOutcome.Incomplete(cause)
      def replace(documents: Seq[BsonDocument]): Unit = ()
      def replaceDetached(document: BsonDocument)(onFailure: Throwable => Unit): Unit = ()
      def stamped(field: String): StampedRows = StampedRows.Unswept
      def insert(document: BsonDocument): Boolean = false
      def insertAll(documents: Seq[BsonDocument]): Int = 0
      def take(id: org.bson.BsonValue): Option[BsonDocument] = None
      def delete(ids: Seq[org.bson.BsonValue]): Int = 0
      def increment(id: org.bson.BsonValue, field: String, by: Long, below: Option[Long]): Option[Long] = None
      def raise(id: org.bson.BsonValue, field: String, atLeast: Long): Unit = ()
      def append(id: org.bson.BsonValue, field: String, element: org.bson.BsonValue, keep: Int): Unit = ()
      def scanAbsent(field: String, each: Seq[BsonDocument] => Unit): ScanOutcome = ScanOutcome.Incomplete(cause)
      def editAbsent(field: String, selection: IdSelection, edit: DocumentEdit): Int = 0
    }
    val thrown = the[IllegalStateException] thrownBy KeyedStore.text(broken, noted).all()
    thrown.getMessage shouldBe "keyed store read incomplete"
    thrown.getCause shouldBe cause
  }
}
