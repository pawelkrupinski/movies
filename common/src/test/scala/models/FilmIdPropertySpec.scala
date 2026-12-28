package models

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import tools.Digest

import java.util.Locale

/** What a film's id is, as rules over drawn keys: a new row's id is the same for the same key whenever it is made, is
 *  `f` and fifteen hex digits, differs between keys and between the nonces of one key, and steps past every id taken
 *  and no other; a legacy id is its key verbatim. The bytes of one id are pinned as an example (`FilmKeysSpec` holds
 *  the corpus), since a changed digest would re-id every film. */
class FilmIdPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genTitle: Gen[String] =
    Gen.choose(0, 10).flatMap(Gen.listOfN(_, Gen.oneOf("a", "b", "Z", " ", "ł", "日", "|", "#", "🎬"))).map(_.mkString)
  private val genYear: Gen[Option[Int]] = Gen.option(Gen.oneOf(1931, 1995, 2026))
  private val genKey: Gen[CacheKey]     = for  title <- genTitle; year <- genYear  yield CacheKey(title, year, _.toLowerCase(Locale.ROOT).trim)

  private val CandidateBudget = 50

  /** `taken` that fails the test after `CandidateBudget` asks: a `fresh` that never settles is a failure, not a hang. */
  private def bounded(taken: FilmId => Boolean): FilmId => Boolean = {
    val asked = java.util.concurrent.atomic.AtomicInteger(0)
    id => { if asked.incrementAndGet() > CandidateBudget then fail(s"fresh asked for more than $CandidateBudget candidates"); taken(id) }
  }

  /** The ids `key` is handed out in order: the first, then the one after it once the first is taken, and so on. */
  private def chain(key: CacheKey, length: Int): List[FilmId] =
    (0 until length).foldLeft[List[FilmId]](Nil)((taken, _) => FilmId.fresh(key, bounded(taken.contains)) :: taken).reverse

  "a fresh id" should "be `f` and fifteen lower-case hex digits" in {
    forSeeded(genKey)(key => FilmId.fresh(key, bounded(_ => false)).value should fullyMatch regex "f[0-9a-f]{15}")
  }

  it should "be the same whenever the same key makes it, and differ between keys" in {
    forSeeded(Gen.zip(genKey, genKey)) { (a, b) =>
      FilmId.fresh(a, bounded(_ => false)) shouldBe FilmId.fresh(a, bounded(_ => false))
      (FilmId.fresh(a, bounded(_ => false)) == FilmId.fresh(b, bounded(_ => false))) shouldBe (a == b)
    }
  }

  it should "step past exactly the ids taken: never one of them, and the first id when none of its own are" in {
    forSeeded(Gen.zip(genKey, Gen.choose(0, 4))) { (key, taken) =>
      val ids = chain(key, taken + 1)
      ids.distinct shouldBe ids
      FilmId.fresh(key, bounded(ids.init.contains)) shouldBe ids.last
      ids.init.foreach(id => ids.last should not be id)
    }
  }

  it should "ignore a taken id that is not one of the key's own" in {
    forSeeded(Gen.zip(genKey, genKey, Gen.choose(0, 3))) { (key, other, taken) =>
      val own    = chain(key, taken + 1)
      val others = chain(other, 3).filterNot(own.contains)
      FilmId.fresh(key, bounded(id => own.init.contains(id) || others.contains(id))) shouldBe own.last
    }
  }

  it should "skip the ids taken in any order, and ask no more of `taken` than the candidates it walks" in {
    forSeeded(Gen.zip(genKey, Gen.choose(1, 4))) { (key, taken) =>
      val ids     = chain(key, taken + 1)
      var asked: List[FilmId] = Nil
      val result  = FilmId.fresh(key, bounded(id => { asked = id :: asked; ids.init.contains(id) }))
      result shouldBe ids.last
      asked.reverse shouldBe ids
    }
  }

  it should "name a nonced candidate from the key and `#` and the nonce" in {
    val key = CacheKey("Persepolis", Some(2007), _.toLowerCase(Locale.ROOT))
    FilmId.fresh(key, bounded(_ => false)).value shouldBe "f" + Digest.sha1Hex("persepolis|2007").take(15)
    chain(key, 3).map(_.value) shouldBe List("persepolis|2007", "persepolis|2007#1", "persepolis|2007#2").map(k => "f" + Digest.sha1Hex(k).take(15))
  }

  "a legacy id" should "be the stored key, whichever way the key is given" in {
    forSeeded(genKey) { key =>
      FilmId.legacy(key).value shouldBe StoredMovieRecord.keyFor(key)
      FilmId.legacy(key.cleanTitle, key.year, _.toLowerCase(Locale.ROOT).trim) shouldBe FilmId.legacy(key)
      FilmId.legacy(key).value shouldBe key.normalized + "|" + key.year.fold("")(_.toString)
    }
  }

  "an id" should "give its text back and order as that text does" in {
    forSeeded(Gen.zip(genTitle, genTitle)) { (a, b) =>
      FilmId(a).value shouldBe a
      Ordering[FilmId].compare(FilmId(a), FilmId(b)).sign shouldBe a.compareTo(b).sign
      (FilmId(a) == FilmId(b)) shouldBe (a == b)
    }
  }
}
