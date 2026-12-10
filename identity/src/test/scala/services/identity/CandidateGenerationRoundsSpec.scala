package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, PinConstraints, TitleDecorations}
import services.movies.SingleCountryNormalizer

import scala.collection.mutable

/** Stage A reads its answers in rounds, every one before anything decides (docs/design/resolver-answer-snapshot.md,
 *  stage 1): a decision's reads -- a record, the context, a venue page -- ask the lookups nothing, and a region reads
 *  each record once, so the record its denials read and the one it scores cannot be two versions of one answer (Main
 *  #2712, #2716, #2717: a region asked a record for itself while the corpus held another read). */
class CandidateGenerationRoundsSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer

  /** `inner`, every question asked counted. */
  private final class Counting(inner: IdentityLookups) extends ForwardingIdentityLookups(inner) {
    val asked = mutable.ArrayBuffer.empty[String]
    override def detail(listing: Listing): Answer[Option[DetailFacts]] = { asked += s"page ${listing.key}"; super.detail(listing) }
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = { asked += s"search $query"; super.candidates(query) }
    override def film(tmdbId: TmdbId): Answer[Option[Film]]               = { asked += s"record $tmdbId"; super.film(tmdbId) }
  }

  private def generation(listings: Seq[Listing], lookups: IdentityLookups, corpus: Option[CorpusContext] = None) =
    CandidateGeneration.gathered(listings.sorted.distinctBy(_.key), lookups, normalizer, PinConstraints(Nil), TitleDecorations.None, corpus)

  /** Every read a decision makes of the generation. */
  private def decide(generation: CandidateGeneration): Unit = {
    generation.nodes.foreach(node => generation.sharedOf(node))
    generation.nodes.flatMap(_.listings).foreach(generation.pagePending)
    generation.hitsById.keys.foreach(generation.candidateOf)
    val _ = (generation.recorded, generation.context)
  }

  "a whole resolve's generation" should "ask every question while it is built, and none while it is decided over" in {
    (1L to 6L).foreach { seed =>
      val corpus  = GeneratedIdentityCorpus.generate(seed, normalizer, films = 12, listings = 48)
      val lookups = new Counting(corpus.lookups)
      val built   = generation(corpus.listings, lookups)
      val asked   = lookups.asked.size
      decide(built)
      // A miss -- a read outside the rounds -- would ask here too.
      withClue(s"seed $seed: ")(lookups.asked.drop(asked) shouldBe empty)
      built.records.keySet shouldBe built.hitsById.keySet
    }
  }

  "a region's generation" should "read each of its hits' records once, the one its denials and its scores both read" in {
    (1L to 6L).foreach { seed =>
      val corpus  = GeneratedIdentityCorpus.generate(seed, normalizer, films = 12, listings = 48)
      // A context that has heard of none of them: every hit is filed since it last heard.
      val unheard = IdentityResolver.contextOf(Nil, corpus.lookups, normalizer, PinConstraints(Nil), TitleDecorations.None)
      val lookups = new Counting(corpus.lookups)
      val built   = generation(corpus.listings, lookups, Some(unheard))
      decide(built)
      val records = lookups.asked.filter(_.startsWith("record ")).toSeq
      withClue(s"seed $seed: ")(records.diff(records.distinct) shouldBe empty)
      built.hitsById.keys.foreach(id => built.candidateOf(id).map(_.film) shouldBe built.recorded.get(id).map(_.film))
    }
  }

}
