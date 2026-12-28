package services.contracts

import tools.SpecTimeouts

import org.mongodb.scala.SingleObservableFuture
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.*
import models.{FilmId, ListingKey}
import tools.IsolatedMongoDatabase
import tools.contracts.Implementations

import scala.concurrent.Await

/**
 * ONE behaviour suite for [[FilmIdCounterStore]], run against every implementation on the class
 * path: the `identity_film_ids` collection and the in-memory store. Both must refuse — never
 * overwrite — an entry whose film id or counter is taken, which is what keeps the FilmId map
 * append-only whatever writes to it; and [[FilmIdMapping]] over each must seed the same map.
 */
class FilmIdCounterStoreContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "film-id-counters-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  private def fresh(cls: Class[? <: FilmIdCounterStore]): FilmIdCounterStore = {
    isolatedDatabase.freshCollection(MongoFilmIdCounterStore.Collection)
    Implementations.construct(cls, _.getTypeName match {
      case "org.mongodb.scala.MongoDatabase" => Some(isolatedDatabase.database)
      case _                                 => None
    }).fold(missing => fail(missing), identity)
  }

  private val implementations =
    Implementations.of(classOf[FilmIdCounterStore], classOf[MongoFilmIdCounterStore], classOf[InMemoryFilmIdCounterStore])

  private def film(id: String, listings: Int) =
    IdSeeding.Film(FilmId(id), (1 to listings).map(i => ListingKey.Native(s"venue$i", s"https://venue$i/$id", id): ListingKey).toSet)

  "the FilmIdCounterStore implementations" should "include the in-memory store and the Mongo store" in {
    implementations.map(_.getSimpleName) should contain allOf ("InMemoryFilmIdCounterStore", "MongoFilmIdCounterStore")
  }

  implementations.foreach { cls =>
    val name = cls.getSimpleName

    it should s"[$name] refuse, never overwrite, an entry whose film id or counter is already stored" in {
      val store = fresh(cls)
      store.insert(Seq(FilmIdCounter(FilmId("belle|2013"), 1), FilmIdCounter(FilmId("f00a"), 2))) shouldBe 2
      store.insert(Seq(FilmIdCounter(FilmId("belle|2013"), 9), FilmIdCounter(FilmId("dune|2021"), 2), FilmIdCounter(FilmId("dune|2021"), 3))) shouldBe 1
      store.allChecked().required.sortBy(_.counter) shouldBe Seq(FilmIdCounter(FilmId("belle|2013"), 1), FilmIdCounter(FilmId("f00a"), 2), FilmIdCounter(FilmId("dune|2021"), 3))
    }

    it should s"[$name] seed the same map through FilmIdMapping, and add nothing on a second run" in {
      val mapping = new FilmIdMapping(fresh(cls))
      val today   = Seq(film("small", 1), film("big", 3), film("mid", 2))
      mapping.append(today) shouldBe Right(3)
      mapping.append(today :+ film("new", 5)) shouldBe Right(1)
      mapping.append(today :+ film("new", 5)) shouldBe Right(0)
      mapping.load().map(_.entries) shouldBe Right(Seq(
        FilmIdCounter(FilmId("big"), 1), FilmIdCounter(FilmId("mid"), 2), FilmIdCounter(FilmId("small"), 3), FilmIdCounter(FilmId("new"), 4)))
    }
  }

  // An entry the store cannot decode failed the whole read, which stopped every film id being
  // assigned until the collection was edited by hand. It is skipped now — but what it holds is not
  // freed: its film id stays refused by the store's `_id`, so it is still never handed out twice.
  "MongoFilmIdCounterStore" should "skip an entry it cannot decode, never handing its film id out again" in {
    val store = fresh(classOf[MongoFilmIdCounterStore])
    store.insert(Seq(FilmIdCounter(FilmId("belle|2013"), 1))) shouldBe 1
    Await.result(isolatedDatabase.database.getCollection(MongoFilmIdCounterStore.Collection)
      .insertOne(org.mongodb.scala.Document("_id" -> "dune|2021", "counter" -> "two")).toFuture(), SpecTimeouts.Io)
    store.allChecked().required shouldBe Seq(FilmIdCounter(FilmId("belle|2013"), 1))
    val mapping = new FilmIdMapping(store)
    mapping.append(Seq(film("dune|2021", 1), film("arrival|2016", 1))) shouldBe Right(1)
    mapping.load().map(_.counterOf(FilmId("arrival|2016"))) shouldBe Right(Some(2L))
  }

  // An `_id` that is no text is no film id, but its counter stays reserved: the next film is numbered past it.
  it should "reserve the counter of an entry whose _id is no text" in {
    val store = fresh(classOf[MongoFilmIdCounterStore])
    Await.result(isolatedDatabase.database.getCollection(MongoFilmIdCounterStore.Collection)
      .insertOne(org.mongodb.scala.Document("_id" -> 12, "counter" -> 5L)).toFuture(), SpecTimeouts.Io)
    val read = store.allChecked().required
    read.map(_.counter) shouldBe Seq(5L)
    read.map(_.filmId.value.startsWith("\u0000undecoded:")) shouldBe Seq(true)
    new FilmIdMapping(store).append(Seq(film("arrival|2016", 1))) shouldBe Right(1)
    store.allChecked().required.find(_.filmId == FilmId("arrival|2016")).map(_.counter) shouldBe Some(6L)
  }

  it should "report a read that failed, not an empty map" in {
    val client = org.mongodb.scala.MongoClient(mongoTarget.uri.value)
    val store  = new MongoFilmIdCounterStore(client.getDatabase(isolatedDatabase.database.name))
    client.close()
    store.allChecked().isFailed shouldBe true
  }

  // A store without its unique counter index would not refuse a counter held twice: it refuses to write at all.
  it should "refuse to insert when a counter index of other options is in the way of its unique one" in {
    val store = fresh(classOf[MongoFilmIdCounterStore])
    Await.result(isolatedDatabase.database.getCollection(MongoFilmIdCounterStore.Collection)
      .createIndex(org.mongodb.scala.model.Indexes.ascending("counter"), org.mongodb.scala.model.IndexOptions().sparse(true)).toFuture(), SpecTimeouts.Io)
    val failure = intercept[Exception](store.insert(Seq(FilmIdCounter(FilmId("belle|2013"), 1))))
    (Iterator.iterate[Throwable](failure)(_.getCause).takeWhile(_ != null).map(_.getMessage).mkString(" | ")) should include ("no unique counter index")
  }
}
