package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * Guards the checked-in mobile catalog SEED files (iOS + Android) against the
 * live [[models.Catalog]] render ([[CatalogSeed.expected]]). The apps ship these
 * so a fresh install renders offline AND its first `/api/catalog` fetch already
 * carries the current ETag (a 304 with no body whenever the build is up to date).
 *
 * When a country or city changes this spec FAILS naming [[CatalogSeed.regenerateCommand]];
 * it never writes: a check must leave the tree it checks as it found it.
 */
class CatalogSeedSpec extends AnyFlatSpec with Matchers {

  CatalogSeed.seeds.foreach { rel =>
    s"The bundled catalog seed $rel" should "match the live Catalog render" in {
      val current = CatalogSeed.current(rel)
      withClue(s"Catalog seed $rel is missing/stale. Regenerate it with ${CatalogSeed.regenerateCommand} and commit it. ") {
        current shouldBe CatalogSeed.expected
      }
    }
  }
}
