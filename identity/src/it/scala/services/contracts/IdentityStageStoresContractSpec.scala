package services.contracts

import models.ImdbId
import services.identity.*
import services.identity.agreement.*
import services.identity.measures.Film
import services.identity.vocabulary.{Dependency, VoterFamily}

import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.IsolatedMongoDatabase
import tools.contracts.Implementations

/**
 * ONE behaviour suite for the stores the identity agreement stage and the venue-slot memo keep across a restart
 * ([[AgreementKeys]], [[AgreementVerdicts]], [[VenueSlotFingerprints]]), run against every implementation on the class
 * path: the Mongo collection and the in-memory store. Each holds what its last write left, whatever the batch it wrote in.
 */
class IdentityStageStoresContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "identity-stage-stores-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  private def fresh[T](cls: Class[? <: T], collection: String): T = {
    isolatedDatabase.freshCollection(collection)
    Implementations.construct(cls, _.getTypeName match {
      case "org.mongodb.scala.MongoDatabase" => Some(isolatedDatabase.database)
      case _                                 => None
    }).fold(missing => fail(missing), identity)
  }

  private val keyStores         = Implementations.of(classOf[AgreementKeys], classOf[MongoAgreementKeys], classOf[InMemoryAgreementKeys])
  private val verdictStores     = Implementations.of(classOf[AgreementVerdicts], classOf[MongoAgreementVerdicts], classOf[InMemoryAgreementVerdicts])
  private val fingerprintStores = Implementations.of(classOf[VenueSlotFingerprints], classOf[MongoVenueSlotFingerprints], classOf[InMemoryVenueSlotFingerprints])

  "the identity stage stores" should "include the in-memory store and the Mongo store of each" in {
    (keyStores ++ verdictStores ++ fingerprintStores).map(_.getSimpleName).toSet should contain allOf (
      "InMemoryAgreementKeys", "MongoAgreementKeys", "InMemoryAgreementVerdicts", "MongoAgreementVerdicts",
      "InMemoryVenueSlotFingerprints", "MongoVenueSlotFingerprints")
  }

  keyStores.foreach { cls =>
    val name = cls.getSimpleName

    it should s"[$name] hold no key and a counter at zero before any write" in {
      fresh[AgreementKeys](cls, AgreementKeys.Collection).all() shouldBe AgreementKeys.Held(Nil, 0L)
    }

    it should s"[$name] hold the keys its last replace left, past the batch it writes in, and the counter's high-water mark" in {
      val store = fresh[AgreementKeys](cls, AgreementKeys.Collection)
      val first = (1L to 1100L).map(k => StoredKey(k, s"first-$k"))
      store.replace(Set.empty, first, next = 1101L)
      store.all().next shouldBe 1101L
      store.all().keys.sortBy(_.key) shouldBe first
      store.replace(Set.from(1L to 1050L), Seq(StoredKey(1100L, "moved"), StoredKey(2000L, "new")), next = 2001L)
      val held = store.all()
      held.next shouldBe 2001L
      held.keys.sortBy(_.key) shouldBe (1051L to 1099L).map(k => StoredKey(k, s"first-$k")) ++ Seq(StoredKey(1100L, "moved"), StoredKey(2000L, "new"))
    }
  }

  private def verdict(id: String, listings: Long, withFilm: Boolean) = StoredVerdict(id, listings, Map(Dependency.parse("imdb|title|Klondike") -> 7L),
    Option.when(withFilm)(AgreedFilm(Set(VoterFamily.Imdb), SourceRecord(Film("Klondike", year = Some(2022)), Map("imdb" -> "tt16315948")),
      Map(VoterFamily.Imdb -> "tt16315948"))), rules = "r1",
    filled = Option.unless(withFilm)(StoredFill("venues.current", None, Some(ImdbId("tt46658626")), "filled")),
    correction = Some(StoredCorrection(None, Some("line"), waiting = false)), refused = Option.unless(withFilm)("guard refused it"))

  verdictStores.foreach { cls =>
    val name = cls.getSimpleName

    it should s"[$name] hold the verdicts its last replace left: the ones removed gone, the ones added whole, past the batch it writes in" in {
      val store = fresh[AgreementVerdicts](cls, AgreementVerdicts.Collection)
      store.all() shouldBe Nil
      val first = (1 to 1200).map(n => verdict(f"k$n%04d", n.toLong, withFilm = n % 2 == 0))
      store.replace(Set.empty, first)
      store.all().sortBy(_.id) shouldBe first
      val changed = verdict("k0002", 99L, withFilm = false)
      store.replace((1 to 1100).map(n => f"k$n%04d").toSet - "k0002", Seq(changed))
      store.all().sortBy(_.id) shouldBe changed +: first.drop(1100)
    }
  }

  fingerprintStores.foreach { cls =>
    val name = cls.getSimpleName

    it should s"[$name] hold the fingerprints its updates left, a fingerprint added twice standing once" in {
      val store = fresh[VenueSlotFingerprints](cls, MongoVenueSlotFingerprints.Collection)
      store.all() shouldBe Set.empty
      store.update(Set(1L, 2L, 3L, Long.MinValue), Set.empty)
      store.all() shouldBe Set(1L, 2L, 3L, Long.MinValue)
      store.update(Set(3L, 4L), Set(1L, Long.MinValue))
      store.all() shouldBe Set(2L, 3L, 4L)
    }
  }
}
