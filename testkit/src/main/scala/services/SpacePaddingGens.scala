package services

import org.scalacheck.Gen

/** The padding a scraped site puts round a value (spaces, tabs, newlines and the no-break spaces U+00A0, U+2007, U+202F) and a bare value to pad. */
object SpacePaddingGens {
  val padding: Gen[String] =
    Gen.choose(0, 6).flatMap(Gen.listOfN(_, Gen.oneOf(" ", "\t", "\n", "\u00a0", "\u2007", "\u202f", "\u2003"))).map(_.mkString)

  /** A bare value of 3 to 8 letters and digits, no space in it. */
  val bare: Gen[String] = Gen.choose(3, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "k", "Z", "é", "7", "日"))).map(_.mkString)

  /** `(before, bare, after)`: the padding on each side of a bare value. */
  val padded: Gen[(String, String, String)] = Gen.zip(padding, bare, padding)
}
