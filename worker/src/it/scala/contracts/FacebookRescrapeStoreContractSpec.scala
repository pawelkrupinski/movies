package services.contracts

import models.CardId
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.sharecards.*
import tools.IsolatedMongoDatabase
import tools.contracts.Implementations

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

/**
 * ONE behaviour suite for [[FacebookRescrapeStore]], run against every implementation on the
 * class path: the fleet's Mongo collection, and the in-memory store the drain's specs share
 * between simulated workers. The drain's pacing, retry and rate-limit specs run on the in-memory
 * one; this is what makes them say something about production.
 */
class FacebookRescrapeStoreContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "facebook-rescrape-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  private val collections = new AtomicInteger
  private val t0          = Instant.parse("2026-09-25T16:18:00Z")

  private def fresh(cls: Class[? <: FacebookRescrapeStore]): FacebookRescrapeStore =
    Implementations.construct(cls, _.getTypeName match {
      case "org.mongodb.scala.MongoCollection<org.mongodb.scala.bson.collection.immutable.Document>" =>
        Some(isolatedDatabase.freshCollection(s"facebook_rescrapes_${collections.incrementAndGet()}"))
      case _ => None
    }).fold(missing => fail(missing), identity)

  private val implementations = Implementations.of(classOf[FacebookRescrapeStore], classOf[MongoFacebookRescrapeStore], classOf[InMemoryFacebookRescrapeStore])

  private def page(url: String, at: Instant = t0, country: String = "us") = RescrapeEntry(country, RescrapeTarget.Page(url, previewed = true), at)
  private def film(id: String, at: Instant = t0, country: String = "us") = RescrapeEntry(country, RescrapeTarget.FilmPages(country, CardId(id)), at)

  "the FacebookRescrapeStore implementations" should "include the in-memory store and the Mongo store" in {
    implementations.map(_.getSimpleName) should contain allOf ("InMemoryFacebookRescrapeStore", "MongoFacebookRescrapeStore")
  }

  implementations.foreach { cls =>
    val name = cls.getSimpleName

    it should s"[$name] add an entry once, however often it is asked for" in {
      val store = fresh(cls)
      store.add(Seq(page("a"), page("b"), page("a"))) shouldBe 2
      store.add(Seq(page("a", t0.plusSeconds(60)))) shouldBe 0
      store.waitingPages("us") shouldBe 2
    }

    it should s"[$name] keep a claimed entry asked for again before it completed, due when the later request asked" in {
      val store = fresh(cls)
      store.add(Seq(page("a")))
      val claimed = store.claim("us", RescrapeKind.Page, t0, 5.minutes).get
      store.add(Seq(page("a", t0.plusSeconds(30)))) shouldBe 0
      store.complete(claimed)
      store.waitingPages("us") shouldBe 1
      store.claim("us", RescrapeKind.Page, t0.plusSeconds(29), 5.minutes) shouldBe None
      val again = store.claim("us", RescrapeKind.Page, t0.plusSeconds(30), 5.minutes).get
      again.attempts shouldBe 1
      store.complete(again)
      store.waitingPages("us") shouldBe 0
    }

    it should s"[$name] complete an entry asked for again only BEFORE it was claimed" in {
      val store = fresh(cls)
      store.add(Seq(page("a")))
      store.add(Seq(page("a")))
      store.complete(store.claim("us", RescrapeKind.Page, t0, 5.minutes).get)
      store.waitingPages("us") shouldBe 0
    }

    it should s"[$name] keep pages Facebook never fetched apart, claimed by their own kind, counted with the rest" in {
      val store = fresh(cls)
      store.add(Seq(RescrapeEntry("us", RescrapeTarget.Page("never", previewed = false), t0), page("seen", t0.plusSeconds(1))))
      store.waitingPages("us") shouldBe 2
      store.claim("us", RescrapeKind.Page, t0.plusSeconds(60), 1.minute).map(_.target) shouldBe Some(RescrapeTarget.Page("seen", previewed = true))
      store.claim("us", RescrapeKind.UnfetchedPage, t0.plusSeconds(60), 1.minute).map(_.target) shouldBe
        Some(RescrapeTarget.Page("never", previewed = false))
    }

    // A page queued before Facebook fetched it (nobody had shared it) gains a preview the moment
    // someone shares it; the next card change asks for it as previewed, and it must not keep
    // waiting behind every page Facebook never fetched.
    it should s"[$name] move a page waiting as never fetched to the previewed kind once it is asked for as previewed, never back" in {
      val store = fresh(cls)
      store.add(Seq(RescrapeEntry("us", RescrapeTarget.Page("p", previewed = false), t0)))
      store.add(Seq(page("p", t0))) shouldBe 0
      store.add(Seq(RescrapeEntry("us", RescrapeTarget.Page("p", previewed = false), t0))) shouldBe 0
      store.hasDue("us", RescrapeKind.UnfetchedPage, t0.plusSeconds(60)) shouldBe false
      store.claim("us", RescrapeKind.Page, t0.plusSeconds(60), 1.minute).map(_.target) shouldBe Some(RescrapeTarget.Page("p", previewed = true))
    }

    it should s"[$name] hold a waiting entry to the later of two requests' due times, never the earlier" in {
      val store = fresh(cls)
      store.add(Seq(film("f", t0.plusSeconds(60))))
      store.add(Seq(film("f", t0.plusSeconds(110)))) shouldBe 0
      store.add(Seq(film("f", t0.plusSeconds(30)))) shouldBe 0
      store.claim("us", RescrapeKind.Film, t0.plusSeconds(109), 1.minute) shouldBe None
      store.claim("us", RescrapeKind.Film, t0.plusSeconds(110), 1.minute).map(_.target) shouldBe Some(RescrapeTarget.FilmPages("us", CardId("f")))
    }

    it should s"[$name] hand out the country's oldest due entry of the kind, leased" in {
      val store = fresh(cls)
      store.add(Seq(page("late", t0.plusSeconds(30)), page("early"), page("uk", country = "uk"), film("f")))
      store.hasDue("us", RescrapeKind.Page, t0) shouldBe true
      val claimed = store.claim("us", RescrapeKind.Page, t0, 5.minutes)
      claimed.map(_.target) shouldBe Some(RescrapeTarget.Page("early", previewed = true))
      claimed.map(_.attempts) shouldBe Some(1)
      store.claim("us", RescrapeKind.Page, t0, 5.minutes) shouldBe None                 // "late" not due, "early" leased
      store.claim("us", RescrapeKind.Film, t0, 5.minutes).map(_.target) shouldBe Some(RescrapeTarget.FilmPages("us", CardId("f")))
      store.claim("us", RescrapeKind.Page, t0.plusSeconds(301), 5.minutes).map(_.target) shouldBe Some(RescrapeTarget.Page("early", previewed = true))
    }

    it should s"[$name] complete or retry only the claim it was given, not one made since" in {
      val store = fresh(cls)
      store.add(Seq(page("a")))
      val stale = store.claim("us", RescrapeKind.Page, t0, 1.minute).get
      val fresh2 = store.claim("us", RescrapeKind.Page, t0.plusSeconds(61), 1.minute).get
      store.complete(stale)
      store.waitingPages("us") shouldBe 1
      store.retry(fresh2, t0.plusSeconds(600), services.tasks.AttemptRefund.Refund)
      store.claim("us", RescrapeKind.Page, t0.plusSeconds(599), 1.minute) shouldBe None
      store.claim("us", RescrapeKind.Page, t0.plusSeconds(600), 1.minute).map(_.attempts) shouldBe Some(2)
    }

    it should s"[$name] give out each slot once, and none while held" in {
      val store = fresh(cls)
      store.takeSlot(t0, 20.seconds, 5.seconds) shouldBe true                          // fresh: next at t0+15
      store.takeSlot(t0.plusSeconds(14), 20.seconds, 5.seconds) shouldBe false
      store.takeSlot(t0.plusSeconds(15), 20.seconds, 5.seconds) shouldBe true
      store.holdSlots(t0.plusSeconds(3600))
      store.takeSlot(t0.plusSeconds(3599), 20.seconds, 5.seconds) shouldBe false
      store.holdSlots(t0.plusSeconds(100))                                            // never pulls a hold in
      store.takeSlot(t0.plusSeconds(3599), 20.seconds, 5.seconds) shouldBe false
      store.takeSlot(t0.plusSeconds(3600), 20.seconds, 5.seconds) shouldBe true
    }

    it should s"[$name] keep the slots a schedule: a late taker does not push the next slot back" in {
      val store = fresh(cls)
      store.takeSlot(t0, 20.seconds, 5.seconds) shouldBe true                          // next: t0+15
      store.takeSlot(t0.plusSeconds(15), 20.seconds, 5.seconds) shouldBe true          // on time: next t0+35
      store.takeSlot(t0.plusSeconds(39), 20.seconds, 5.seconds) shouldBe true          // 4 s late: next stays t0+55
      store.takeSlot(t0.plusSeconds(54), 20.seconds, 5.seconds) shouldBe false
      store.takeSlot(t0.plusSeconds(55), 20.seconds, 5.seconds) shouldBe true
      // Idle for ten minutes: at most `slack` banked, so the one after is 15 s on, not a burst.
      store.takeSlot(t0.plusSeconds(655), 20.seconds, 5.seconds) shouldBe true
      store.takeSlot(t0.plusSeconds(669), 20.seconds, 5.seconds) shouldBe false
      store.takeSlot(t0.plusSeconds(670), 20.seconds, 5.seconds) shouldBe true
    }
  }
}
