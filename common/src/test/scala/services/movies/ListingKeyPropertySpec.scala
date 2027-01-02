package services.movies

import models.ListingKey
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties

/** The stored form of a `ListingKey` as a codec: parsing what was serialised gives the key back, two keys
 *  never share a form, and a string no key serialises to is refused as a value, never thrown at. */
class ListingKeyPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  override protected val Cases: Int = 2000

  // Small pools, so two draws often differ in one field only — the case a naive join would merge. No NUL: no venue, page, title or name carries one.
  private val genText: Gen[String] = Gen.oneOf("", "Belle", "Belle (2013)", "Kino Muranów", "ł ó ż", "a b", "https://x.pl/film?id=1", "7", "N", "P")
  private val genYear: Gen[Option[Int]] = Gen.option(Gen.oneOf(1995, 2018, 2026))

  private val genNative: Gen[ListingKey] =
    for  venue <- genText; page <- genText; raw <- genText  yield ListingKey.Native(venue, page, raw)

  private val genPublished: Gen[ListingKey] =
    for  venue <- genText; raw <- genText; year <- genYear; directors <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText)) 
    yield ListingKey.Published(venue, raw, year, directors)

  private val genKey: Gen[ListingKey] = Gen.oneOf(genNative, genPublished)

  // For the order: years of every width and sign, and one a prefix of another as text; text with empty, unicode digits and astral characters.
  private val genAnyYear: Gen[Option[Int]] = {
    val edges  = Gen.oneOf(0, 1, -1, 9, 10, 11, 99, 100, 202, 999, 1000, 2026, 20260, 999999999, 1000000000, -5, -12, -999999999, Int.MaxValue, Int.MinValue)
    val wide   = Gen.choose(Int.MinValue, Int.MaxValue)
    val number = Gen.frequency(3 -> edges, 2 -> wide, 1 -> edges.map(_ / 10), 1 -> edges.map(_ * 10))
    Gen.frequency(1 -> Gen.const(None), 9 -> number.map(Some(_)))
  }
  private val genWideText: Gen[String] = Gen.oneOf("", "7", "10", "9", "2026", "Lalka", "Lalka 2", "ł", "١٢", "５", "𝟙", "a b", "-5")
  /** Keys of one venue and one of two titles, so most pairs are told apart by year or directors. */
  private val genOrdered: Gen[ListingKey] = Gen.frequency(
    1 -> Gen.zip(genWideText, genWideText).map { (page, raw) => ListingKey.Native("v", page, raw) },
    4 -> (for raw <- Gen.oneOf("Lalka", ""); year <- genAnyYear; directors <- Gen.choose(0, 2).flatMap(Gen.listOfN(_, genWideText))
          yield ListingKey.Published("v", raw, year, directors)))

  "the listing order" should "be that of the (venue, kind, page, raw, year as text, directors joined by NUL) tuple" in {
    val tuples = Ordering[(String, Int, String, String, String, String)]
    forSeeded(Gen.zip(genOrdered, genOrdered)) { (a, b) =>
      ListingKey.ordering.compare(a, b).sign shouldBe tuples.compare(ListingKeyPropertySpec.asTuple(a), ListingKeyPropertySpec.asTuple(b)).sign
    }
  }

  /** NUL-joined fragments: well-formed prefixes, wrong tags, missing fields, junk years. */
  private val genFragments: Gen[String] =
    Gen.choose(0, 7).flatMap(Gen.listOfN(_, Gen.oneOf("N", "P", "X", "", "7", "2026", "-1", "a", "99999999999", "\u0000"))).map(_.mkString("\u0000"))

  "parse" should "give back the key serialised, whichever shape and however empty its fields" in {
    forSeeded(genKey)(key => ListingKey.parse(ListingKey.serialised(key)) shouldBe Some(key))
  }

  "serialised" should "tell two keys apart whenever they differ in any field" in {
    forSeeded(Gen.zip(genKey, genKey)) { (a, b) =>
      (ListingKey.serialised(a) == ListingKey.serialised(b)) shouldBe (a == b)
    }
  }

  "parse of a string no key serialises to" should "be None for a Native key missing a field, never an exception" in {
    forSeeded(genNative) { key =>
      val fields = ListingKey.serialised(key).split("\u0000", -1).toList
      (1 until fields.size).foreach(n => ListingKey.parse(fields.take(n).mkString("\u0000")) shouldBe None)
    }
  }

  it should "never throw on text of the right pieces in the wrong places, and keep what it reads a key's own form" in {
    forSeeded(genFragments) { text =>
      ListingKey.parse(text).foreach(key => ListingKey.parse(ListingKey.serialised(key)) shouldBe Some(key))
    }
  }
}

object ListingKeyPropertySpec {
  /** The tuple the listing order used to build per comparison: its specification. */
  def asTuple(k: ListingKey): (String, Int, String, String, String, String) = k match {
    case ListingKey.Native(v, id, raw)          => (v, 0, id, raw, "", "")
    case ListingKey.Published(v, raw, year, ds) => (v, 1, "", raw, year.fold("")(_.toString), ds.mkString("\u0000"))
  }
}
