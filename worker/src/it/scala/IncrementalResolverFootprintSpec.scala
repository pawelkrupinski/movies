package services.identity

import integration.Reachable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer


/** What the model keeps per listing beside the corpus: which listing it holds and which family it is
 *  in. Two maps over the same keys kept a hash node each per listing, and the family id boxed —
 *  ~12 MB on worker-us's ~104k listings (live dump, 2026-09-29). */
class IncrementalResolverFootprintSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val Listings   = 2000

  "the model" should "keep one entry per listing for what it holds and which family it is in" in {
    val listings = FilmsAtHelios.listings(Listings)
    val model = new IncrementalResolver(NoFilmLookups, normalizer, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore)
    model.batch(seen = listings)
    model.familyOf.size shouldBe Listings
    val kept  = Reachable.count(model, outside = Seq[AnyRef](NoFilmLookups, normalizer))
    val nodes = kept.getOrElse("scala.collection.mutable.HashMap$Node", 0L)
    val boxed = kept.getOrElse("java.lang.Integer", 0L)
    info(s"per listing: ${nodes.toDouble / Listings} hash nodes, ${boxed.toDouble / Listings} boxed Integers")
    // 22 nodes and 7.6 boxed Integers per listing across the whole model while `held` and
    // `familyOfKey` were two maps; one entry per key takes a node and the family id's box off each.
    // Each search title is also asked of IMDb in every language (`CandidateQuery.ImdbTitled`): ~2.5 nodes more per
    // bare-titled listing here, ~2 MB of worker-us's 75 MB model (identity measure 37187831422 vs base 37187834739).
    withClue("hash nodes per listing: ")(nodes.toDouble / Listings should be < 24.5)
    withClue("boxed Integers per listing: ")(boxed.toDouble / Listings should be < 7.0)
  }
}
