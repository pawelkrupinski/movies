package services.identity
package adapters

import models.{CinemaMovie, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.Question
import services.identitymodel.{IdentityModelMetrics, ModelInputGate}
import services.tmdb.PendingListingStore
import services.titles.TitleNormalizer

/** The input gate judges a take-up by the one instant it is handed (CLAUDE.md, "Read once"): every held listing's wait
 *  is that instant less its own start, whichever listings the gate holds. */
class ModelInputGateClockSpec extends AnyFlatSpec with Matchers {
  private def listing(title: String): Listing =
    Listing.of(Multikino, CinemaMovie(models.Movie(title = title), Multikino, None, Some(s"https://multikino.pl/$title"), None, Nil, Nil, Nil),
      TitleNormalizer.forCountry(models.Country.Poland))

  "a take-up" should "judge each resumed listing's wait by the instant it is given" in {
    val store = new PendingListingStore.InMemory
    val held  = Seq(listing("Lalka"), listing("Dune"))
    store.update(held.map(l => PendingListingStore.Pending(l.key, None, 1000L)), Nil)
    val ready = new ListingReadiness {
      def awaiting(listing: Listing): Set[Question] = Set.empty
      def ask(listing: Listing, questions: Set[Question]): Unit = ()
    }
    val seconds = Seq.newBuilder[Double]
    val metrics = new IdentityModelMetrics {
      def batch(batch: services.identitymodel.ModelBatch): Unit = (); def rebuilt(): Unit = (); def takeUpFailed(): Unit = ()
      override def promoted(heldSeconds: Seq[Double], phase: IdentityModelMetrics.Phase): Unit = { seconds ++= heldSeconds; () }
    }
    new ModelInputGate(ready, store, metrics).resume(held, now = 61000L)
    seconds.result() shouldBe Seq(60.0, 60.0)
  }
}
