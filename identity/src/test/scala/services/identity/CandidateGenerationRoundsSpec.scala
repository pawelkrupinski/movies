package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, PinConstraints, TitleDecorations}
import services.movies.SingleCountryNormalizer

import scala.collection.mutable

/** Stage A reads its answers in rounds, every one before anything decides (docs/design/resolver-answer-snapshot.md,
 *  stage 1): a decision's reads -- a record, the context, a venue page -- ask the lookups nothing, and a region reads
 *  each record once, so the record its denials read and the one it scores cannot be two versions of one answer (Main
 *  #2712, #2716, #2717: a region asked a record for itself while the corpus held another read). */
class CandidateGenerationRoundsSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer

  /** `inner`, every question asked counted. */
  private final class Counting(inner: IdentityLookups) extends InterceptedLookups(inner) {
    val asked = mutable.ArrayBuffer.empty[String]
    protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] = {
      read match {
        case LookupRead.Page(listing) => asked += s"page ${listing.key}"
        case LookupRead.Search(query) => asked += s"search $query"
        case LookupRead.Record(film)  => asked += s"record $film"
        case _                        => ()
      }
      ask
    }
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
      val corpus  = GeneratedIdentityCorpus.standard(seed, normalizer)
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
      val corpus  = GeneratedIdentityCorpus.standard(seed, normalizer)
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
