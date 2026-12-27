package services.contracts

import java.time.Instant

import services.identity.staging.*

import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.IsolatedMongoDatabase

/**
 * ONE behaviour suite for the staging screen's documents ([[StagingDocuments]]), run against the Mongo collection and the
 * in-memory store alike: each lists what was put, reads bodies by id past a batch, replaces a document by its id and
 * removes by id; the Mongo one also expires a resolved document through its TTL index.
 */
class StagingDocumentsContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "staging-documents-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  private val at = tools.MongoTtlSpecClock.Pinned.instant()
  private def doc(id: String, body: String = "{}", kind: String = "cluster", expireAt: Option[Instant] = None) =
    StagingDoc(id, "pl", kind, at, body, expireAt)

  private def stores: Seq[(String, () => StagingDocuments)] = Seq(
    "InMemoryStagingDocuments" -> (() => new InMemoryStagingDocuments),
    "MongoStagingDocuments"    -> (() => new MongoStagingDocuments(isolatedDatabase.freshCollection(IdentityStaging.Collection))))

  stores.foreach { case (name, fresh) =>
    "the staging documents" should s"[$name] hold nothing before any write" in {
      val store = fresh()
      store.index() shouldBe Nil
      store.bodies(Seq("pl|c|a")) shouldBe Map.empty
    }

    it should s"[$name] list every document put, bodies by id past a batch, a put over an id replacing it" in {
      val store = fresh()
      val many  = (1 to 1100).map(n => doc(f"pl|c|k$n%04d", s"body-$n"))
      store.put(many :+ doc("pl|beat", "beat-body", kind = "beat"))
      store.index().map(_.id).toSet shouldBe many.map(_.id).toSet + "pl|beat"
      store.index().find(_.id == "pl|beat") shouldBe Some(StagingEntry("pl|beat", "pl", "beat", at))
      store.bodies(many.map(_.id) :+ "pl|c|k0001").size shouldBe 1100
      store.bodies(Seq("pl|c|k0007", "pl|c|missing")) shouldBe Map("pl|c|k0007" -> "body-7")
      store.put(Seq(doc("pl|c|k0007", "rewritten")))
      store.bodies(Seq("pl|c|k0007")) shouldBe Map("pl|c|k0007" -> "rewritten")
    }

    it should s"[$name] remove the documents of the ids it is given, past a batch, and tolerate an id it lacks" in {
      val store = fresh()
      val many  = (1 to 1100).map(n => doc(f"pl|c|k$n%04d"))
      store.put(many)
      store.remove(many.take(1050).map(_.id) :+ "pl|c|missing" :+ "pl|c|k0001")
      store.index().map(_.id).sorted shouldBe many.drop(1050).map(_.id)
    }
  }

  "the Mongo staging documents" should "keep a resolved document's expiry, and expire it by a TTL index made by the first write" in {
    val collection = isolatedDatabase.freshCollection(IdentityStaging.Collection)
    val store      = new MongoStagingDocuments(collection)
    val expiry     = at.plusSeconds(7200)
    store.put(Seq(doc("pl|r|a", kind = "resolved", expireAt = Some(expiry)), doc("pl|c|b")))
    MongoStagingDocuments.decode(scala.concurrent.Await.result(
      collection.find(org.mongodb.scala.model.Filters.eq("_id", "pl|r|a")).head(), tools.SpecTimeouts.Io)) shouldBe
      doc("pl|r|a", kind = "resolved", expireAt = Some(expiry))
    shouldHaveIndex(isolatedDatabase.database, IdentityStaging.Collection)(_.get("expireAfterSeconds").isDefined)
  }

  "IdentityStaging over a country's database" should "publish a country's staging clusters, resolutions and beat to its collection, and read them back" in {
    val staging = IdentityStaging.in(Some(isolatedDatabase.database))
    isolatedDatabase.freshCollection(IdentityStaging.Collection)
    def cluster(key: String, resolvedAt: Option[Long] = None) =
      StagedCluster(key, Nil, 0, StagedTake(None, None, "NoCandidate", 0.0), modelGaps = 0, onTmdb = false, Nil, 0, 0, since = 1L, resolvedAt = resolvedAt)
    val beat = StagingBeat(at = at.toEpochMilli, staging = 1, shown = 1, resolved = 1, openByKind = Map.empty, modelGaps = 0)
    staging.publish("pl", Seq(cluster("a")), Nil, beat, resolved = Seq(cluster("b", Some(at.toEpochMilli))), keptFor = java.time.Duration.ofHours(1))
    staging.ofCountry("pl").map(_.key) shouldBe Seq("a")
    val read = staging.read(Map.empty)
    read.map(_.country) shouldBe Seq("pl")
    read.flatMap(_.changed.map(_.key)).sorted shouldBe Seq("a", "b")
    read.flatMap(_.beat) shouldBe Seq(beat)
    staging.publish("pl", Nil, Seq("a"), beat)
    staging.ofCountry("pl") shouldBe Nil
  }
}
