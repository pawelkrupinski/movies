package services.identity.agreement

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{PosterQuestion, Question}

/** [[AgreementPass]]: one apply's budgets, validation window and the questions it hands to the queue. */
class AgreementPassSpec extends AnyFlatSpec with Matchers {
  private def poster(url: String): PosterQuestion = PosterQuestion.Venue(url)
  private val (first, second, third) = (poster("https://a"), poster("https://b"), poster("https://c"))
  private val record = Question.Record(TmdbId(1))
  private def pass(corrections: Int = 5, backfills: Int = 5) = new AgreementPass(1L, corrections, backfills)

  "A budget" should "grant its allowance, then refuse, and be overdrawn only once asked past it" in {
    val budget = new AgreementPass.Budget(2)
    (budget.left, budget.overdrawn) shouldBe ((true, false))
    budget.spend() shouldBe true
    (budget.left, budget.overdrawn) shouldBe ((true, false))
    budget.spend() shouldBe true
    (budget.left, budget.overdrawn) shouldBe ((false, false))
    budget.spend() shouldBe false
    (budget.left, budget.overdrawn) shouldBe ((false, true))
  }

  "A budget of none" should "refuse the first asking and be overdrawn after it" in {
    val budget = new AgreementPass.Budget(0)
    (budget.left, budget.overdrawn) shouldBe ((false, false))
    budget.spend() shouldBe false
    budget.overdrawn shouldBe true
  }

  "An apply" should "spend its fresh reads and its backfills apart, and be spent once either was asked for past its allowance" in {
    val apply = pass(corrections = 1, backfills = 1)
    apply.spent shouldBe false
    (apply.freshLeft, apply.backfillLeft) shouldBe ((true, true))
    apply.fresh() shouldBe true
    (apply.freshLeft, apply.backfillLeft, apply.spent) shouldBe ((false, true, false))
    apply.backfill() shouldBe true
    apply.spent shouldBe false
    apply.fresh() shouldBe false
    apply.spent shouldBe true

    val backfilling = pass(corrections = 1, backfills = 1)
    backfilling.backfill() shouldBe true
    backfilling.backfill() shouldBe false
    backfilling.spent shouldBe true
  }

  "An apply with no full validation asked" should "validate none of the clean verdicts it meets" in {
    val apply = pass()
    apply.validatesNext shouldBe false
    apply.cleanMet()
    apply.validatesNext shouldBe false
  }

  "An apply's full validation" should "read again exactly the budget of clean verdicts from the one it starts at" in {
    val apply = pass()
    apply.validateFrom(2, 3)
    val reads = (0 until 7).map { _ => val read = apply.validatesNext; apply.cleanMet(); read }
    reads shouldBe Seq(false, false, true, true, true, false, false)
  }

  "A wait" should "put its posters among the correction posters and every other question among the asked" in {
    val apply = pass()
    apply.waitedOn(StageWaits.ClusterWait(1L, Set(Question.Poster(first), record)))
    apply.correctionPosters shouldBe Set(first)
    apply.asked shouldBe Set(record)
  }

  "The questions an apply wants" should "keep every question asked that is no poster tried before, whatever the poster cap" in {
    val apply = pass()
    apply.asked ++= Set(record, Question.Poster(first))
    apply.wanted(0, _ == record) shouldBe Set(record, Question.Poster(first))
  }

  "The questions an apply wants" should "drain the correction posters and the renewed ones up to the cap, those not tried first, then by id" in {
    val apply = pass()
    apply.correctionPosters ++= Set(first, second, third)
    val tried: Question => Boolean = _ == Question.Poster(first)
    apply.wanted(3, tried) shouldBe Set(first, second, third).map(Question.Poster(_))
    apply.wanted(2, tried) shouldBe Set(second, third).map(Question.Poster(_))
    apply.wanted(1, tried) shouldBe Set(Question.Poster(second))
  }

  "A poster asked again" should "drain with the correction posters rather than wait on its own" in {
    val apply = pass()
    apply.asked ++= Set(Question.Poster(first), Question.Poster(second))
    apply.correctionPosters += third
    apply.wanted(1, _ == Question.Poster(first)) shouldBe Set(Question.Poster(second), Question.Poster(third))
  }
}
