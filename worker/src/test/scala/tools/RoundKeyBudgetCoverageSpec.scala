package tools

import java.nio.file.{Files, Paths}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * Every shape of round key the agreement stage decides over (a type extending `HeldAnswers.Key`, `SourcedKey` or `SnapshotKey`
 * in `services.identity.agreement`) is named in `RoundAllocationBudgetsSpec.Covers`: the scenario whose
 * `tools.costs.PerformanceBudgets` row holds what decisions over it allocate. On 2026-12-03 a refactor that made each search
 * and record a round of its own quadrupled an apply's allocation and no budget saw it; a new round shape has its budget
 * before it has a caller.
 */
class RoundKeyBudgetCoverageSpec extends AnyFlatSpec with Matchers {
  private val Agreement = Paths.get("identity/src/main/scala/services/identity/agreement")
  private val Budgets   = Paths.get("identity/src/test/scala/services/identity/agreement/RoundAllocationBudgetsSpec.scala")

  /** `trait|class|object Name ... extends [HeldAnswers.]Key|SourcedKey|SnapshotKey`, the declaration's own header only. */
  private val KeyShape = """(?s)\b(?:trait|class|object)\s+(\w+)[^{;=]{0,400}?\bextends\s+(?:HeldAnswers\.)?(?:Key|SourcedKey|SnapshotKey)\b""".r

  /** The bases themselves, declared in `HeldAnswers`: shapes extend them, they are no shape. `AskedAgain` and
   *  `AskedAgainSnapshotKey` refine a base (a key an inline ask can change), `AfterRound` wraps one such key to read it after a
   *  round: each is held by the budget of the keys it marks or wraps. */
  private val Bases = Set("Key", "SourcedKey", "SnapshotKey", "AskedAgain", "AskedAgainSnapshotKey", "AfterRound")

  private def shapesIn(source: String): Seq[String] = KeyShape.findAllMatchIn(source).map(_.group(1)).filterNot(Bases).toSeq

  private def unnamedIn(covers: String, shapes: Seq[String]): Seq[String] = shapes.filterNot(shape => covers.contains(s""""$shape""""))

  private def agreementSources: Seq[String] = {
    val files = Files.list(Agreement)
    try files.toArray.toSeq.map(_.asInstanceOf[java.nio.file.Path]).filter(_.toString.endsWith(".scala")).map(Files.readString)
    finally files.close()
  }

  "the shapes of round keys" should "be found where they are declared, by their base, and not a key's own sub-shapes" in {
    shapesIn("final case class Found(imdb: String) extends SnapshotKey[Answer[Option[Int]]] {") shouldBe Seq("Found")
    shapesIn("sealed trait PosterKey[A] extends HeldAnswers.SnapshotKey[A] {\n  def x: Int\n}") shouldBe Seq("PosterKey")
    shapesIn("final case class Cast(via: Dependency.Via, id: Int) extends RecordKey[Option[Seq[String]]] {") shouldBe empty
  }

  it should "fail on a new shape no scenario names" in {
    val added = shapesIn("sealed trait HoldKey[A] extends HeldAnswers.SourcedKey[A, KeySource] { def x: Int }")
    unnamedIn("Map(\"posters\" -> Seq(\"PosterKey\"))", Seq("PosterKey") ++ added) shouldBe Seq("HoldKey")
  }

  "every round key shape of the agreement stage" should "name the scenario of RoundAllocationBudgetsSpec that holds its allocation" in {
    val shapes = agreementSources.flatMap(shapesIn).distinct
    shapes should not be empty
    val missing = unnamedIn(Files.readString(Budgets), shapes)
    withClue("a round shape no allocation budget holds: add it to RoundAllocationBudgetsSpec.Covers under the scenario whose budget " +
      "(tools.costs.PerformanceBudgets) its decisions' rounds are measured by, or give it a scenario and a row: ")(missing shouldBe empty)
  }
}
