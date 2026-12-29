package services.readmodel

import models.{CardId, ScreeningId}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class ScreeningMemoSpec extends AnyFlatSpec with Matchers {

  private def written(n: Int) = WrittenScreening(n, Some(n + 1))

  "the screening memo" should "give back every row id exactly as it was put, the card's own and a legacy one" in {
    val memo = new ScreeningMemo
    val rows = Map(ScreeningId("lalka|2026|poznan|Kino Muza") -> written(1), ScreeningId("lalka|2026|warszawa|Kinoteka") -> written(2),
                   ScreeningId("legacy-row-id") -> written(3))
    memo.update(CardId("lalka|2026"), rows)
    memo.of(CardId("lalka|2026")) shouldBe rows
    memo.ids(CardId("lalka|2026")).toSet shouldBe rows.keySet
    memo.holdsAny(CardId("lalka|2026")) shouldBe true
    memo.holds(ScreeningId("lalka|2026|poznan|Kino Muza")) shouldBe true
    memo.holds(ScreeningId("legacy-row-id")) shouldBe true
    memo.holds(ScreeningId("other|2026|poznan|Kino Muza")) shouldBe false
  }

  it should "hold one venue suffix string for every card screening at that venue" in {
    // Held whole, US's 99k row ids were 10.8 MB of distinct strings; the venue suffix is shared.
    val memo = new ScreeningMemo
    memo.update(CardId("lalka|2026"), Map(ScreeningId("lalka|2026|poznan|Kino Muza") -> written(1)))
    memo.update(CardId("vincent|2026"), Map(ScreeningId("vincent|2026|poznan|Kino Muza") -> written(2)))
    val suffixes = classOf[ScreeningMemo].getDeclaredField("byCard")
    suffixes.setAccessible(true)
    val byCard = suffixes.get(memo).asInstanceOf[scala.collection.mutable.HashMap[String, Map[String, WrittenScreening]]]
    val (a, b) = (byCard("lalka|2026").keys.head, byCard("vincent|2026").keys.head)
    a shouldBe "poznan|Kino Muza"
    assert(a eq b)
  }

  it should "forget a row of a card, a row of whichever card holds it, and a card with its last row" in {
    val memo = new ScreeningMemo
    memo.update(CardId("lalka|2026"), Map(ScreeningId("lalka|2026|poznan|Kino Muza") -> written(1), ScreeningId("lalka|2026|poznan|Rialto") -> written(2)))
    memo.update(CardId("vincent|2026"), Map(ScreeningId("vincent|2026|poznan|Rialto") -> written(3)))
    memo.forget(CardId("lalka|2026"), ScreeningId("lalka|2026|poznan|Kino Muza"))
    memo.ids(CardId("lalka|2026")) shouldBe Seq(ScreeningId("lalka|2026|poznan|Rialto"))
    memo.forget(ScreeningId("vincent|2026|poznan|Rialto"))
    memo.holdsAny(CardId("vincent|2026")) shouldBe false
    memo.update(CardId("lalka|2026"), Map.empty)
    thePoint {
      memo.holdsAny(CardId("lalka|2026")) shouldBe false
      memo.of(CardId("lalka|2026")) shouldBe Map.empty
    }
  }

  it should "keep finding a whole id by id alone after some of the card's rows are replaced" in {
    val memo = new ScreeningMemo
    memo.update(CardId("c"), Map(ScreeningId("c|v") -> written(1), ScreeningId("stray1") -> written(2)))
    memo.updateRows(CardId("c"), Seq(ScreeningId("stray1") -> written(3), ScreeningId("stray2") -> written(4), ScreeningId("c|w") -> written(5)))
    memo.get(CardId("c"), ScreeningId("stray1")) shouldBe Some(written(3))
    memo.size(CardId("c")) shouldBe 4
    memo.forget(ScreeningId("stray1"))
    memo.holds(ScreeningId("stray2")) shouldBe true
    memo.forget(ScreeningId("stray2"))
    thePoint {
      memo.holds(ScreeningId("stray2")) shouldBe false
      memo.holds(ScreeningId("c|w")) shouldBe true
    }
  }

  it should "find a row by id alone through its card prefix, and a whole one only while any is held" in {
    val memo = new ScreeningMemo
    memo.update(CardId("a|b"), Map(ScreeningId("a|b|c|d") -> written(1)))
    memo.update(CardId("a"), Map(ScreeningId("a|x") -> written(2), ScreeningId("stray") -> written(3)))
    memo.holds(ScreeningId("a|b|c|d")) shouldBe true
    memo.holds(ScreeningId("a|x")) shouldBe true
    memo.holds(ScreeningId("stray")) shouldBe true
    memo.holds(ScreeningId("a|b|c")) shouldBe false
    memo.forget(ScreeningId("stray"))
    memo.holds(ScreeningId("stray")) shouldBe false
    memo.update(CardId("b"), Map(ScreeningId("stray2") -> written(4)))
    memo.holds(ScreeningId("stray2")) shouldBe true
    memo.update(CardId("b"), Map(ScreeningId("b|y") -> written(5)))
    memo.holds(ScreeningId("stray2")) shouldBe false
    memo.forget(ScreeningId("a|b|c|d"))
    memo.holdsAny(CardId("a|b")) shouldBe false
    memo.forgetCard(CardId("a"))
    thePoint {
      memo.holds(ScreeningId("a|x")) shouldBe false
    }
  }

  // The heal asks `holds` / `forget` by id alone, ~3 times per missing venue, under the projector's
  // lock: a walk of every card, building a key per card, made a mass heal on the US corpus millions
  // of allocations long. A lookup now costs the id's own few `|`-prefixes.
  it should "look a row up by id without walking every card" in {
    val memo  = new ScreeningMemo
    (0 until 50_000).foreach(n => memo.update(CardId(s"film$n|2026"), Map(ScreeningId(s"film$n|2026|chicago|Venue $n") -> written(n))))
    val clock = tools.Stopwatch.start()
    (0 until 2_000).foreach { n =>
      memo.holds(ScreeningId(s"absent$n|2026|chicago|Venue")) shouldBe false
      memo.forget(ScreeningId(s"absent$n|2026|chicago|Venue"))
    }
    memo.holds(ScreeningId("film7|2026|chicago|Venue 7")) shouldBe true
    clock.millis should be < 1000L
  }

  it should "read and replace single rows of a card, the card's own and a legacy one, keeping the rest" in {
    val memo = new ScreeningMemo
    memo.update(CardId("lalka|2026"), Map(ScreeningId("lalka|2026|poznan|Kino Muza") -> written(1), ScreeningId("lalka|2026|poznan|Rialto") -> written(2)))
    memo.get(CardId("lalka|2026"), ScreeningId("lalka|2026|poznan|Rialto")) shouldBe Some(written(2))
    memo.contains(CardId("lalka|2026"), ScreeningId("lalka|2026|poznan|Absent")) shouldBe false
    memo.size(CardId("lalka|2026")) shouldBe 2
    memo.updateRows(CardId("lalka|2026"), Seq(ScreeningId("lalka|2026|poznan|Rialto") -> written(7), ScreeningId("legacy-row-id") -> written(8)))
    memo.of(CardId("lalka|2026")) shouldBe Map(ScreeningId("lalka|2026|poznan|Kino Muza") -> written(1),
      ScreeningId("lalka|2026|poznan|Rialto") -> written(7), ScreeningId("legacy-row-id") -> written(8))
    memo.holds(ScreeningId("legacy-row-id")) shouldBe true
    memo.forget(ScreeningId("legacy-row-id"))
    thePoint {
      memo.holds(ScreeningId("legacy-row-id")) shouldBe false
    }
  }

  // Each of the US's ~100k rows held its input hash as Some(Integer): 32 bytes beside its own 24 (dump 2026-10-04).
  // A whole-film reprojection hands the memo every row of the card anew — ~3.9k a call on worker-us, 321 calls an hour —
  // almost all as they were. Replaced whole, each card's rows lived until its next reprojection, minutes: promoted to the
  // old generation every time, to die there.
  it should "keep the rows a card is given again as they were, the very objects, and the card's rows whole when none moved" in {
    val memo  = new ScreeningMemo
    val ids   = (1 to 200).map(n => ScreeningId(s"lalka|2026|poznan|Venue $n"))
    memo.update(CardId("lalka|2026"), ids.zipWithIndex.map { case (id, n) => id -> written(n) }.toMap)
    def byCard = { val f = classOf[ScreeningMemo].getDeclaredField("byCard"); f.setAccessible(true)
      f.get(memo).asInstanceOf[scala.collection.mutable.HashMap[String, Map[String, WrittenScreening]]]("lalka|2026") }
    val held  = byCard
    memo.update(CardId("lalka|2026"), ids.zipWithIndex.map { case (id, n) => id -> written(n) }.toMap)
    assert(byCard eq held, "the card's rows were replaced though none moved")
    memo.update(CardId("lalka|2026"), ids.zipWithIndex.map { case (id, n) => id -> written(if n == 7 then 99 else n) }.toMap.removed(ids(3)))
    thePoint {
      memo.get(CardId("lalka|2026"), ids(7)) shouldBe Some(written(99))
      memo.get(CardId("lalka|2026"), ids(3)) shouldBe None
      memo.size(CardId("lalka|2026")) shouldBe 199
      ids.indices.filterNot(Set(3, 7)).foreach(n => assert(memo.get(CardId("lalka|2026"), ids(n)).get eq held(s"poznan|Venue ${n + 1}"), ids(n).value))
    }
  }

  "a written row" should "keep its input hash unboxed, and read back what it was given" in {
    classOf[WrittenScreening].getDeclaredFields.map(_.getType).filterNot(_.isPrimitive) shouldBe empty
    WrittenScreening(7, Some(9)).input shouldBe Some(9)
    WrittenScreening(7, Some(0)).input shouldBe Some(0)
    WrittenScreening(7, None).input shouldBe None
    WrittenScreening(7, None) should not be WrittenScreening(7, Some(0))
    WrittenScreening(7, Some(9)) shouldBe WrittenScreening(7, Some(9))
    WrittenScreening(7, Some(9)).output shouldBe 7
  }

  // The memo's bookkeeping, read where it is kept: a card with no rows holds no entry, and the count of whole-id keys
  // is what lets a lookup by id skip every card.
  private def held(memo: ScreeningMemo, name: String): AnyRef = {
    val field = classOf[ScreeningMemo].getDeclaredField(name)
    field.setAccessible(true)
    field.get(memo)
  }
  private def cardsHeld(memo: ScreeningMemo): Set[String] =
    held(memo, "byCard").asInstanceOf[scala.collection.mutable.HashMap[String, Map[String, WrittenScreening]]].keySet.toSet
  private def wholeKeys(memo: ScreeningMemo): Int = held(memo, "wholeKeys").asInstanceOf[Int]

  "replacing a card's rows" should "drop a row that is no longer there while the others stay as they were" in {
    val memo = new ScreeningMemo
    memo.update(CardId("c"), Map(ScreeningId("c|a") -> written(1), ScreeningId("c|b") -> written(2)))
    memo.update(CardId("c"), Map(ScreeningId("c|a") -> written(1)))
    memo.of(CardId("c")) shouldBe Map(ScreeningId("c|a") -> written(1))
    memo.size(CardId("c")) shouldBe 1
  }

  it should "hold no entry for a card given no rows, new to the memo or not" in {
    val memo = new ScreeningMemo
    memo.update(CardId("never"), Map.empty)
    memo.updateRows(CardId("never"), Nil)
    memo.update(CardId("c"), Map(ScreeningId("c|a") -> written(1)))
    memo.update(CardId("c"), Map.empty)
    thePoint {
      cardsHeld(memo) shouldBe empty
    }
  }

  "adding rows to a card the memo has not seen" should "hold them as that card's" in {
    val memo = new ScreeningMemo
    memo.updateRows(CardId("new"), Seq(ScreeningId("new|a") -> written(1)))
    memo.of(CardId("new")) shouldBe Map(ScreeningId("new|a") -> written(1))
  }

  "the whole-id count" should "count a row whose id is not under its card, and no other" in {
    val memo = new ScreeningMemo
    memo.update(CardId("c"), Map(ScreeningId("c|v") -> written(1)))
    wholeKeys(memo) shouldBe 0
    memo.update(CardId("c2"), Map(ScreeningId("zzzz") -> written(2)))              // not the card's prefix
    wholeKeys(memo) shouldBe 1
    memo.update(CardId("c3"), Map(ScreeningId("x|yyyy") -> written(3)))            // a `|` in the right place, the wrong card
    wholeKeys(memo) shouldBe 2
    memo.update(CardId("c4"), Map(ScreeningId("c4|") -> written(4)))               // the card's name and a bar: no venue
    wholeKeys(memo) shouldBe 3
    thePoint {
      memo.of(CardId("c2")) shouldBe Map(ScreeningId("zzzz") -> written(2))
      memo.of(CardId("c3")) shouldBe Map(ScreeningId("x|yyyy") -> written(3))
      memo.of(CardId("c4")) shouldBe Map(ScreeningId("c4|") -> written(4))
    }
  }

  it should "count only the rows a replacement adds, and drop the one a forgotten row held" in {
    val memo = new ScreeningMemo
    memo.update(CardId("c"), Map(ScreeningId("c|v") -> written(1), ScreeningId("stray1") -> written(2)))
    wholeKeys(memo) shouldBe 1
    memo.updateRows(CardId("c"), Seq(ScreeningId("stray1") -> written(3), ScreeningId("stray2") -> written(4), ScreeningId("c|w") -> written(5)))
    wholeKeys(memo) shouldBe 2
    memo.forget(CardId("c"), ScreeningId("c|v"))
    wholeKeys(memo) shouldBe 2
    memo.forget(CardId("c"), ScreeningId("stray1"))
    thePoint {
      wholeKeys(memo) shouldBe 1
    }
  }

  "forgetting a card's last row" should "forget the card" in {
    val memo = new ScreeningMemo
    memo.update(CardId("c"), Map(ScreeningId("c|a") -> written(1)))
    memo.forget(CardId("c"), ScreeningId("c|a"))
    thePoint {
      cardsHeld(memo) shouldBe empty
    }
  }
}
