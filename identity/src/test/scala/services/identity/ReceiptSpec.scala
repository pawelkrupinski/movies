package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{AgreementVerdicts, StoredVerdict, VerdictIndex, AgreementSources, AnswerChanges, InMemoryAgreementVerdicts}
import services.identity.vocabulary.{Dependency, Question, Receipt, VoterFamily}

import scala.collection.immutable.HashMap
import tools.ThePoint.thePoint

/** A verdict's receipt as it is kept: the map it was made as, in its order, without a node and a boxed digest an entry. */
class ReceiptSpec extends AnyFlatSpec with Matchers {

  private def dependency(n: Int): Dependency = n % 3 match {
    case 0 => Dependency.Answer(Question.Family(VoterFamily.values(n % VoterFamily.values.length), s"title|Film $n"))
    case 1 => Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(n)))
    case _ => Dependency.Asked(Question.Family(VoterFamily.Imdb, s"record|film-$n"))
  }
  private def reads(size: Int, from: Int = 0): Map[Dependency, Long] = (from until from + size).map(n => dependency(n) -> (n * 7919L - 5)).toMap

  "a receipt" should "read as the map it was made of, at every size, in the order that map iterates" in {
    thePoint {
      (0 to 40).foreach { size =>
        val made = reads(size)
        val kept = Receipt.of(made)
        kept shouldBe made
        kept.size shouldBe size
        kept.toSeq shouldBe made.toSeq
        kept.keysIterator.toSeq shouldBe made.keysIterator.toSeq
        kept.valuesIterator.toSeq shouldBe made.valuesIterator.toSeq
        made.foreach { case (read, digest) => kept.get(read) shouldBe Some(digest); kept.contains(read) shouldBe true }
        reads(5, from = 1000).keys.foreach { absent => kept.get(absent) shouldBe None; kept.contains(absent) shouldBe false }
      }
    }
  }

  it should "be a plain map again once changed" in {
    val kept = Receipt.of(reads(20))
    val gone = dependency(3)
    thePoint {
      kept.removed(gone) shouldBe reads(20).removed(gone)
      kept.updated(gone, 1L) shouldBe reads(20).updated(gone, 1L)
      (kept ++ reads(3, from = 500)) shouldBe (reads(20) ++ reads(3, from = 500))
      Receipt.empty shouldBe Map.empty[Dependency, Long]
      HashMap.from(kept) shouldBe kept
      kept.hashCode shouldBe reads(20).hashCode
    }
  }

  it should "be itself when made of itself" in {
    val kept = Receipt.of(reads(12))
    thePoint {
      Receipt.of(kept) should be theSameInstanceAs kept
    }
  }

  "a decoded verdict" should "keep its receipt as one" in {
    val verdict = StoredVerdict("k", 42L, reads(30), None)
    val decoded = AgreementVerdicts.decode(AgreementVerdicts.encode(verdict))
    thePoint {
      decoded shouldBe verdict
      decoded.reads shouldBe a[Receipt]
    }
  }

  "the verdict index" should "hold the receipt of a verdict filed as one" in {
    val held  = new InMemoryAgreementVerdicts
    val index = new VerdictIndex(new AgreementSources.VerdictSource { val stored = held; val changes = AnswerChanges.Unknown })
    val filed  = StoredVerdict("k", 42L, reads(30), None)
    index.file(filed)
    thePoint {
      index.get("k").map(_.reads) shouldBe Some(filed.reads)
      index.get("k").get.reads shouldBe a[Receipt]
      index.byListings(42L, VerdictIndex.Verdicts.Takes).get.reads shouldBe a[Receipt]
    }
  }

  it should "hold the dependency a twin was read as once, when loaded with the verdicts stored" in {
    val held = new InMemoryAgreementVerdicts
    held.replace(Set.empty, Seq(StoredVerdict("a", 1L, reads(20), None), StoredVerdict("b", 2L, reads(20, from = 10), None)))
    val index = new VerdictIndex(new AgreementSources.VerdictSource { val stored = held; val changes = AnswerChanges.Unknown })
    index.load()
    val (a, b) = (index.get("a").get.reads, index.get("b").get.reads)
    val shared = dependency(15)
    thePoint {
      a.keys.find(_ == shared).get should be theSameInstanceAs b.keys.find(_ == shared).get
      a shouldBe reads(20)
      b shouldBe reads(20, from = 10)
    }
  }

  "3000 verdicts' receipts of 32 reads" should "hold under two thirds of what the hash maps they were made as did" in {
    val dependencies = (0 until 6000).map(dependency)
    def made(n: Int): Map[Dependency, Long] = (0 until 32).map(i => dependencies((n * 7 + i * 13) % 6000) -> (n * 31L + i * 1_000_003L)).toMap
    val maps     = (0 until 3000).map(made).toArray
    val receipts = maps.map(Receipt.of)
    // JOL's layout of each graph, the shared dependencies taken out: exact, where the heap in use the specs beside this one
    // move (Main #3454 read the maps at 1.86 MB of their 4.7). Taken out as a difference of two totals, never a layout's
    // `subtract`: that keys objects by ADDRESS, and a collection between the two parses moves them (a landing check
    // running every identity spec read the maps at 0.00 MB, run 49168722316).
    def heldBeside(root: AnyRef): Long = Footprint.beside(dependencies, root)
    val mapBytes  = heldBeside(maps)
    val keptBytes = heldBeside(receipts)
    info(f"hash maps ${mapBytes / 1e6}%.2f MB, receipts ${keptBytes / 1e6}%.2f MB (the dependencies shared)", None)
    thePoint {
      receipts.map(_.size).sum shouldBe maps.map(_.size).sum
      keptBytes.toDouble should be < mapBytes * 0.65
    }
  }
}
