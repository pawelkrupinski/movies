package services.identity

import models.{FilmId, ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.ResolverDecision

/** The index's per-key maps are views of its one entry map, as the entries stand: read, changed by copy, never written through. */
class ListingEntriesSpec extends AnyFlatSpec with Matchers {
  private val first   = ListingKey.Published("helios", "Lalka", None, Nil)
  private val second  = ListingKey.Published("helios", "Obcy", None, Nil)
  private val ref     = StoredFilmRef(FilmId("f1"), Some(TmdbId(1)))
  private val cluster = ClusterId.Matched(TmdbId(1))

  "the previous-film view" should "hold the keys that have one, count them, and give a changed copy without touching the entries" in {
    val entries = new ListingEntries
    entries.place(first, ref)
    entries.cluster(second, cluster)
    val view = entries.previousOf
    view.contains(first) shouldBe true
    view.contains(second) shouldBe false
    (view.size, view.knownSize, view.isEmpty) shouldBe (1, 1, false)
    view.removed(first) shouldBe empty
    view.removed(second) shouldBe Map(first -> ref)
    view.updated(second, ref) shouldBe Map(first -> ref, second -> ref)
    view shouldBe Map(first -> ref)
    entries.clusterOf shouldBe Map(second -> cluster)
    entries.unplace(first)
    (view.isEmpty, entries.get(first)) shouldBe (true, None)
  }

  "the entries" should "hold a waiting decision on its listings' previous films: none where the store shows none" in {
    val entries = new ListingEntries
    val waiting = ResolverDecision(Seq(first), None, 0.0, ResolverDecision.Basis.OwnMatch, Nil)()
    entries.heldOverPrevious(Seq(waiting), _ => true, _ => None) shouldBe Seq(waiting)
  }
}
