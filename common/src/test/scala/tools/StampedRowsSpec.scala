package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

/** The sweepable view of a store's rows: those stamped before a cutoff, deleted only while their stamp is still the one read. */
class StampedRowsSpec extends AnyFlatSpec with Matchers {
  private val t0 = Instant.parse("2026-12-26T10:00:00Z")

  private def rows(entries: (String, Instant)*): ConcurrentHashMap[String, Instant] = {
    val map = new ConcurrentHashMap[String, Instant]()
    entries.foreach((key, at) => map.put(key, at))
    map
  }

  "the unswept store" should "have nothing to sweep and delete nothing" in {
    StampedRows.Unswept.stampedBefore(t0) shouldBe Nil
    StampedRows.Unswept.deleteIfStill(Seq("a" -> t0)) shouldBe 0
  }

  "an in-map store" should "name the rows stamped strictly before the cutoff, with their stamps" in {
    val store = StampedRows.inMap(rows("old" -> t0.minusSeconds(10), "edge" -> t0, "new" -> t0.plusSeconds(10)))(identity)
    store.stampedBefore(t0).toSet shouldBe Set("old" -> t0.minusSeconds(10))
    store.stampedBefore(t0.plusMillis(1)).toSet shouldBe Set("old" -> t0.minusSeconds(10), "edge" -> t0)
    store.stampedBefore(t0.minusSeconds(100)) shouldBe Nil
  }

  it should "delete a row only while its stamp is the one given, counting what it deleted" in {
    val map   = rows("a" -> t0, "b" -> t0, "c" -> t0)
    val store = StampedRows.inMap(map)(identity)
    map.put("b", t0.plusSeconds(5)) // restamped since it was read
    store.deleteIfStill(Seq("a" -> t0, "b" -> t0, "gone" -> t0)) shouldBe 1
    map.containsKey("a") shouldBe false
    map.get("b") shouldBe t0.plusSeconds(5)
    map.containsKey("c") shouldBe true
  }

  it should "compare stamps to the millisecond, as a stored Date does" in {
    val map   = rows("a" -> t0.plusNanos(400000))
    val store = StampedRows.inMap(map)(identity)
    store.deleteIfStill(Seq("a" -> t0)) shouldBe 1
    map.isEmpty shouldBe true
    val other = rows("b" -> t0.plusMillis(1))
    StampedRows.inMap(other)(identity).deleteIfStill(Seq("b" -> t0)) shouldBe 0
    other.containsKey("b") shouldBe true
  }

  "a mirrored store" should "read the durable rows, delete from both, and answer with the durable count" in {
    val durable = rows("a" -> t0.minusSeconds(1), "b" -> t0.minusSeconds(2))
    val mirror  = rows("a" -> t0.minusSeconds(1))
    val store   = StampedRows.mirrored(StampedRows.inMap(durable)(identity), StampedRows.inMap(mirror)(identity))
    store.stampedBefore(t0).map(_._1).toSet shouldBe Set("a", "b")
    store.deleteIfStill(Seq("a" -> t0.minusSeconds(1), "b" -> t0.minusSeconds(2))) shouldBe 2
    durable.isEmpty shouldBe true
    mirror.isEmpty shouldBe true
  }
}
