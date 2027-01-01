package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CacheKeyStoredSpec extends AnyFlatSpec with Matchers {

  private val lower: String => String = _.toLowerCase(java.util.Locale.ROOT)

  "A key read from the store" should "answer to its stored key, whatever its display title says" in {
    val stored = CacheKey.stored("La luz que imaginamos", "la luz|2026")
    stored shouldBe CacheKey("La Luz", Some(2026), lower)
    stored.year shouldBe Some(2026)
    stored.cleanTitle shouldBe "La luz que imaginamos"
  }

  it should "hold no year when the stored key has none or a non-numeric one" in {
    CacheKey.stored("Dune", "dune").year shouldBe None
    CacheKey.stored("Dune", "dune|n/a") shouldBe CacheKey("dune", None, lower)
  }

  "A key" should "differ by normalized title or year, and from anything that is not a key" in {
    val key = CacheKey("Dune", Some(2021), lower)
    key shouldBe CacheKey("DUNE", Some(2021), lower)
    key should not be CacheKey("Dune", Some(2024), lower)
    key should not be CacheKey("Arrival", Some(2021), lower)
    key.equals("dune|2021") shouldBe false
    key.hashCode shouldBe CacheKey("DUNE", Some(2021), lower).hashCode
  }

  it should "move to another year keeping its title and normalized form" in {
    val key = CacheKey("Dune", Some(2021), lower).atYear(None)
    key.year shouldBe None
    key.cleanTitle shouldBe "Dune"
    key.normalized shouldBe "dune"
  }
}
