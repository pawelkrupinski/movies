package services

import org.scalacheck.Gen
import org.scalacheck.rng.Seed
import org.scalatest.matchers.should.Matchers

/**
 * Properties with FIXED seeds, small sizes and fast: each case draws from `Seed(BaseSeed + i)`,
 * so a run is the same every time and a failure's clue names the case's seed and its input —
 * `forSeeded` over a `Gen` with the seed printed, the one place the pilot's specs share.
 * No shrinking: the printed input is the reproducer.
 */
trait SeededProperties { self: Matchers =>
  protected val Cases: Int      = 100
  protected val MaxSize: Int    = 12
  protected val BaseSeed: Long  = 20261227L

  protected def forSeeded[A, B](gen: Gen[A])(property: A => B): Unit =
    (0 until Cases).foreach { i =>
      val seed  = Seed(BaseSeed + i)
      val input = gen.pureApply(Gen.Parameters.default.withSize(MaxSize), seed)
      withClue(s"case $i, seed ${BaseSeed + i}, input $input: ")(property(input))
    }
}
