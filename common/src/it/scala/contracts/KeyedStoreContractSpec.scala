package services.contracts

import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.Await
import scala.concurrent.duration.*

import org.mongodb.scala.ObservableFuture
import org.scalatest.BeforeAndAfterAll
import tools.{DocumentExpiry, InMemoryStoreDocuments, IsolatedMongoDatabase, KeyedStoreContract, MongoStoreDocuments, SpecTimeouts}

/** [[KeyedStoreContract]] over Mongo's documents as well as the in-memory ones. */
class KeyedStoreContractSpec extends KeyedStoreContract with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "keyed-store-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  protected lazy val clock: java.time.Clock = tools.MongoTtlSpecClock.Pinned
  private val collections = new AtomicInteger
  private val expiry      = DocumentExpiry("at", 1.hour)

  private def mongoCollection(name: String) = isolatedDatabase.freshCollection(s"keyed_${name}_${collections.incrementAndGet()}")

  protected def implementations: Seq[(String, Option[DocumentExpiry] => tools.StoreDocuments)] = Seq(
    "InMemoryStoreDocuments" -> (e => e.fold(new InMemoryStoreDocuments())(InMemoryStoreDocuments.expiring(_, clock))),
    "MongoStoreDocuments"    -> (e => MongoStoreDocuments.of(mongoCollection("docs"), e)))

  "MongoStoreDocuments with an expiry" should "keep a TTL index on the expiry's field" in {
    val collection = mongoCollection("ttl")
    MongoStoreDocuments.of(collection, Some(expiry))
    tools.Eventually.eventually {
      val indexes = Await.result(collection.listIndexes().toFuture(), SpecTimeouts.Io)
      indexes.find(_.get("key").exists(_.asDocument.containsKey("at"))).flatMap(_.get("expireAfterSeconds"))
        .map(_.asNumber.longValue) shouldBe Some(3600L)
    }
  }
}
