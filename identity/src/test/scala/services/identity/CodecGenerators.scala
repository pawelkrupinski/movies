package services.identity

import org.scalacheck.Gen

/** The drawn texts the codec property specs share: up to eight characters from accents, CJK, emoji, a no-break space,
 *  a quote and a space, so every stored text meets what a title or a name can hold. */
object CodecGenerators {
  val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "0", " ", "\u00a0", "|", "\"", "\\", "é", "ł", "日", "🎬", "$"))).map(_.mkString)

  /** None to three texts. */
  val genTexts: Gen[Seq[String]] = Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText))
}
