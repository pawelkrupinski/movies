package services.identity.vocabulary

import java.time.LocalDate

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The value semantics of the hashed values a corpus holds a million of: how they compare, hash and print. */
class SortedValuesSpec extends AnyFlatSpec with Matchers {

  "a cast" should "equal the cast of the same pairs, and hash as the array per name it replaced" in {
    val pairs = Seq(Seq(11, 12), Seq(21), Seq(31, 32, 33))
    val cast  = FilmCast.ofPairs(pairs).get
    cast shouldBe FilmCast.ofPairs(pairs).get
    cast should not be FilmCast.ofPairs(pairs.reverse).get
    cast should not be (pairs: Any)
    cast.hashCode shouldBe java.util.Arrays.deepHashCode(pairs.map(_.toArray).toArray[Object])
    cast.toString shouldBe "FilmCast(3)"
  }

  "screening days" should "hash by their days and their season" in {
    val day = LocalDate.of(2026, 10, 2)
    ScreeningDays.of(Seq(day)).hashCode shouldBe (31 + day.toEpochDay.toInt) * 31 + Option.empty[Int].##
    ScreeningDays.ofSeason(day).hashCode shouldBe ScreeningDays.ofSeason(day.plusDays(1)).hashCode
    ScreeningDays.ofSeason(day).hashCode should not be ScreeningDays.None.hashCode
  }

  "sorted hashes" should "hash as their array, and print their kind, count, unit and hash" in {
    val words = ProseWords.ofHashes(Seq(30, 10, 20))
    words.hashCode shouldBe java.util.Arrays.hashCode(Array(10, 20, 30))
    words.toString shouldBe f"ProseWords(3 words #${words.hashCode}%08x)"
    ProseWords.None.toString shouldBe "ProseWords()"
  }

  it should "be sorted into an array of their own, the caller's left as it was" in {
    val read = Array(30, 10, 30, 20, 99)
    SortedHashes.sortedDistinct(read, 4) shouldBe Array(10, 20, 30)
    read shouldBe Array(30, 10, 30, 20, 99)
  }

  "a receipt" should "be empty only when it holds no read, and spread a hash over its high bits" in {
    Receipt.empty.isEmpty shouldBe true
    Receipt.of(Map(Dependency.Answer(Question.Family(VoterFamily.Imdb, "title|Lalka")) -> 1L)).isEmpty shouldBe false
    Receipt.spread(0x12345678).shouldBe(0x12345678 ^ 0x1234)
  }
}
