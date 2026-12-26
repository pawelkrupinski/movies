package services.identity

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.Question

import scala.collection.mutable

/** The model's input gate: what each listing waits on, asked and asked again, however the gate is composed. */
class ListingReadinessSpec extends AnyFlatSpec with Matchers {
  private val listing = FilmTable.listing(KinoMuza, "Lalka")
  private val page    = Question.VenuePage(listing.key)

  /** A venue page that is unread until requested, the requests it was handed noted. */
  private final class Pages extends PageWait {
    val requested = mutable.ListBuffer.empty[Listing]
    def awaiting(l: Listing): Boolean = !requested.contains(l)
    def request(l: Listing): Unit     = requested += l
  }

  "the page gate" should "wait on an unread page, ask for it only when its question is asked, and be ready once it is read" in {
    val pages = new Pages
    val gate  = ListingReadiness.ofPage(pages)
    gate.awaiting(listing) shouldBe Set(page)
    gate.ask(listing, Set.empty)
    pages.requested shouldBe Nil
    gate.ask(listing, Set(page))
    pages.requested.toList shouldBe List(listing)
    gate.awaiting(listing) shouldBe Set.empty
    ListingReadiness.ofPage(PageWait.Never).awaiting(listing) shouldBe Set.empty
  }

  "a combined gate" should "wait on every question of its parts, and ask and retry through each of them" in {
    val retried = mutable.ListBuffer.empty[Set[Question]]
    val first   = ListingReadiness.ofPage(new Pages)
    val second  = new ListingReadiness {
      private val poster = Question.Find(models.ImdbId("tt1"))
      def awaiting(l: Listing): Set[Question]               = Set(poster)
      def ask(l: Listing, questions: Set[Question]): Unit = ()
      override def retry(l: Listing, waiting: Set[Question]): Unit = retried += waiting
    }
    val gate = ListingReadiness.all(first, second)
    gate.awaiting(listing) shouldBe Set(page, Question.Find(models.ImdbId("tt1")))
    gate.retry(listing, Set(page))
    retried.toList shouldBe List(Set(page))
  }

  "the always-ready gate" should "wait on nothing and ask nothing" in {
    ListingReadiness.Always.awaiting(listing) shouldBe Set.empty
    ListingReadiness.Always.ask(listing, Set(page)) shouldBe (())
    ListingReadiness.Always.retry(listing, Set(page)) shouldBe (())
  }
}
