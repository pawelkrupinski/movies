package services.identity.staging

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** [[IdentityStaging.wantedIds]] and [[IdentityStaging.partsOf]]: what a screen's read fetches and how it files it, over the index alone. */
class StagingReadSpec extends AnyFlatSpec with Matchers {
  private val (t1, t2, t3) = (Instant.parse("2026-12-01T00:00:00Z"), Instant.parse("2026-12-02T00:00:00Z"), Instant.parse("2026-12-03T00:00:00Z"))
  private val pl           = Seq(StagingEntry("PL|beat", "PL", "beat", t3), StagingEntry("PL|c|a", "PL", "cluster", t1), StagingEntry("PL|r|b", "PL", "resolved", t2))
  private val uk           = Seq(StagingEntry("UK|c|z", "UK", "cluster", t1))
  private val byCountry    = Map("PL" -> pl, "UK" -> uk)

  "A read" should "want every body of a country with no cursor, and its beat and the clusters at or after its cursor otherwise" in {
    thePoint {
      IdentityStaging.wantedIds(byCountry, Map.empty).toSet shouldBe Set("PL|beat", "PL|c|a", "PL|r|b", "UK|c|z")
      IdentityStaging.wantedIds(byCountry, Map("PL" -> t2, "UK" -> t2)).toSet shouldBe Set("PL|beat", "PL|r|b")
      IdentityStaging.wantedIds(byCountry, Map("PL" -> t2)).toSet shouldBe Set("PL|beat", "PL|r|b", "UK|c|z")
    }
  }

  it should "file each country's keys and cursor from its index, sorted by country, the cursor kept where nothing is newer" in {
    val parts = IdentityStaging.partsOf(byCountry, Map.empty, Map("UK" -> t2))
    thePoint {
      parts.map(_.country) shouldBe Seq("PL", "UK")
      parts.map(_.keys) shouldBe Seq(Seq("a", "b"), Seq("z"))
      parts.map(_.cursor) shouldBe Seq(Some(t2), Some(t1))
      IdentityStaging.partsOf(Map("UK" -> Seq(StagingEntry("UK|beat", "UK", "beat", t1))), Map.empty, Map("UK" -> t2)).head.cursor shouldBe Some(t2)
    }
  }
}
