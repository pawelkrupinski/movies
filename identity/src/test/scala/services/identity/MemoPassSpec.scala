package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Dependency, Memo, Question}

/** A memo's checks: dropped one by one, and the filings read once a pass, a new pass reading them afresh. */
class MemoPassSpec extends AnyFlatSpec with Matchers {
  private val record = Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(913760)))
  private final case class Cached(reads: Map[Dependency, Long])

  private def memo = {
    val held = new Memo[String, Cached](_.reads, _.readsTmdb)
    held.put("k", Cached(Map(record -> 2L)))
    held
  }

  "a check" should "be dropped by uncheck, and the entry stand no more" in {
    val held = memo
    held.check("k", stamp = 7L, version = 0L)
    held.isChecked("k") shouldBe true
    held.uncheck("k")
    held.isChecked("k") shouldBe false
    held.clean("k", 7L, 0L, _ => Some(Set.empty)) shouldBe false
  }

  "the filings since a version" should "be read once a pass, and again in the next" in {
    val held = memo
    held.check("k", stamp = 7L, version = 0L)
    held.clean("k", 7L, 1L, _ => Some(Set.empty)) shouldBe true     // nothing filed since 0: the filings since 0 are read, and held
    held.check("k", stamp = 7L, version = 0L)
    held.clean("k", 7L, 1L, _ => Some(Set(record.filing))) shouldBe true   // the same pass: the filings it read stand
    held.newPass()
    held.check("k", stamp = 7L, version = 0L)
    held.clean("k", 7L, 1L, _ => Some(Set(record.filing))) shouldBe false  // a new pass reads them again: the record was filed
  }

  "the traces waiting to be written" should "be empty only with no removal and no hand-over pending" in {
    val waiting = CoalescedTraceWrites.Waiting
    val family  = StoredFamilyId("f1")
    waiting.Empty.isEmpty.shouldBe(true)
    waiting.Empty.copy(removed = Set(family)).isEmpty.shouldBe(false)
    waiting.Empty.copy(pending = scala.collection.immutable.VectorMap(family -> (() => Nil: IterableOnce[ListingTrace]))).isEmpty.shouldBe(false)
  }
}
