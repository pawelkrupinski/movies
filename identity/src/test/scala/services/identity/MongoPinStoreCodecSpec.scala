package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A pin survives the `identity_pins` document shape whole: every claim, both listing-key shapes
 *  (a Published key with and without its year and directors). */
class MongoPinStoreCodecSpec extends AnyFlatSpec with Matchers {

  "the pin document" should "round-trip every fixture pin, keyed by the pin's id" in {
    KnownCasePins.all.foreach { pin =>
      val doc = MongoPinStore.encode(pin)
      doc.get("_id").map(_.asString.getValue) shouldBe Some(pin.id)
      MongoPinStore.decode(doc) shouldBe Right(pin)
    }
  }

  it should "come back under the id it was stored under, so a re-asserted pin is refused and a removal finds it" in {
    // The decoder builds a key's directors as whatever collection it reads them into; an id hashed from the
    // collection's toString ("List()" stored, "Vector()" read) refused nothing and removed nothing (CI run 37758508401).
    KnownCasePins.all.foreach { pin =>
      val doc = MongoPinStore.encode(pin)
      MongoPinStore.decode(doc).toOption.map(_.id) shouldBe doc.get("_id").map(_.asString.getValue)
    }
  }

  it should "decode an unreadable document as its failure rather than throwing" in {
    val failure = MongoPinStore.decode(org.mongodb.scala.bson.collection.immutable.Document("_id" -> "x", "kind" -> "is-film"))
    failure.left.map(_.getMessage) shouldBe Left("an is-film pin names no tmdbId")
  }

  it should "refuse a never-film pin without its film and an unknown kind, each as its failure" in {
    import org.mongodb.scala.bson.collection.immutable.Document
    val base = MongoPinStore.encode(KnownCasePins.all.head)
    MongoPinStore.decode(base + ("kind" -> "never-film") - "tmdbId").left.map(_.getMessage) shouldBe Left("a never-film pin names no tmdbId")
    MongoPinStore.decode(base + ("kind" -> "maybe-film")).isLeft shouldBe true
    MongoPinStore.decode(Document("_id" -> "x")).isLeft shouldBe true
  }
}

/** The keyed pin store over documents: a disabled one (no database) reads nothing and refuses writes; a held one lists,
 *  removes and ignores a stored document that is no pin. */
class KeyedPinStoreSpec extends AnyFlatSpec with Matchers {
  private final class Stored(documents: Option[tools.StoreDocuments]) extends KeyedPinStore(documents)

  "a pin store without a database" should "hold no pin, refuse an insert, and delete nothing" in {
    val store = new Stored(None)
    store.all() shouldBe Nil
    val refused = intercept[IllegalStateException](store.insert(KnownCasePins.all.head))
    refused.getMessage shouldBe "identity_pins: no database"
    store.delete(KnownCasePins.all.head.id) shouldBe false
  }

  "a pin store over documents" should "list what it inserted and delete a pin once" in {
    val store = new Stored(Some(new tools.InMemoryStoreDocuments()))
    KnownCasePins.all.foreach(store.insert)
    store.all().toSet shouldBe KnownCasePins.all.toSet
    store.delete(KnownCasePins.all.head.id) shouldBe true
    store.delete(KnownCasePins.all.head.id) shouldBe false
    store.all().toSet shouldBe KnownCasePins.all.tail.toSet
  }

  "the pin codec" should "ignore a document that is no pin" in {
    KeyedPinStore.Codec.decode(org.mongodb.scala.bson.collection.immutable.Document("_id" -> "x", "kind" -> "is-film")) shouldBe None
  }

  // WorkerErrorLogRate / WebErrorLogRate: a stored pin that no longer decodes is ignored, so the resolver stops honouring a
  // judgement someone made; the line names the pin so it can be repaired.
  it should "log a stored document that is no pin at ERROR with its id, and ignore it" in {
    import org.mongodb.scala.bson.collection.immutable.Document
    val lines = _root_.tools.LogCapture.errorsThisThread(KeyedPinStore.getClass.getName.stripSuffix("$")) {
      KeyedPinStore.Codec.decode(Document("_id" -> "pin-7", "kind" -> "is-film")) shouldBe None
    }
    lines shouldBe Seq("identity_pins: undecodable pin Some(BsonString{value='pin-7'}); ignored")
  }
}
