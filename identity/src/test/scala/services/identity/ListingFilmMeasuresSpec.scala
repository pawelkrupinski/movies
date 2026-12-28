package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{ListingFilmMeasures, Measure}

/** A listing's measures against a film are a map of fixed keys over one array, like any map to read, and a copy when changed; and
 *  a corpus context's per-key groups answer lookups alone. */
class ListingFilmMeasuresSpec extends AnyFlatSpec with Matchers {
  private val keys     = ListingFilmMeasures.Keys
  private val measures = new ListingFilmMeasures(Array.tabulate[Measure](keys.length)(i => Measure.Number(i.toDouble)))

  "a map of a listing's measures" should "read each fixed key, its default for no other, and iterate them in slot order" in {
    measures.get("director") shouldBe Some(Measure.Number(keys.indexOf("director").toDouble))
    measures.get("nothing") shouldBe None
    measures("title") shouldBe Measure.Number(0.0)
    a[NoSuchElementException] should be thrownBy measures("nothing")
    (measures.getOrElse("year.delta", Measure.Missing("x")), measures.getOrElse("nothing", Measure.Missing("x"))) shouldBe
      (Measure.Number(keys.indexOf("year.delta").toDouble), Measure.Missing("x"))
    (measures.contains("country"), measures.contains("nothing")) shouldBe (true, false)
    measures.keysIterator.toSeq shouldBe keys
    measures.valuesIterator.toSeq shouldBe keys.indices.map(i => Measure.Number(i.toDouble))
    (measures.size, measures.knownSize, measures.isEmpty) shouldBe (keys.length, keys.length, false)
  }

  it should "change one key into another such map, any other change into an ordinary one, and leave itself alone" in {
    val moved = measures.updated("title", Measure.Category("match"))
    moved shouldBe a[ListingFilmMeasures]
    val last = measures.updated(keys.last, Measure.Category("match"))   // every slot's key, not only the first
    last shouldBe a[ListingFilmMeasures]
    last(keys.last) shouldBe Measure.Category("match")
    (moved("title"), measures("title")) shouldBe (Measure.Category("match"), Measure.Number(0.0))
    val widened = measures.updated("extra", Measure.Category("x"))
    widened.size shouldBe keys.length + 1
    widened should not be a[ListingFilmMeasures]
    measures.updated("title", "no measure": Any).size shouldBe keys.length   // a value of another kind is no slot's
    val without = measures.removed("title")
    (without.size, without.contains("title"), measures.removed("nothing") eq measures) shouldBe (keys.length - 1, false, true)
  }

  "a keyed view of a context's groups" should "answer lookups, and say so for anything else" in {
    val view = CorpusContext.KeyedView[String, Int](key => Option.when(key == "a")(1))
    (view.get("a"), view.get("b")) shouldBe (Some(1), None)
    an[UnsupportedOperationException] should be thrownBy view.iterator
    an[UnsupportedOperationException] should be thrownBy view.removed("a")
    an[UnsupportedOperationException] should be thrownBy view.updated("a", 2)
  }
}
