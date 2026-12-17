package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, Dependency}
import services.identity.vocabulary.toAnswer
import tools.ThePoint.thePoint

/** A lookup's answer kept Unknown through every combination: a gap is never read as "no film". */
class AnswerSpec extends AnyFlatSpec with Matchers {
  "an answer" should "map what is known and leave a gap a gap" in {
    thePoint {
      Answer.Known(2).map(_ * 3) shouldBe Answer.Known(6)
      (Answer.Unknown: Answer[Int]).map(_ * 3) shouldBe Answer.Unknown
    }
  }

  it should "fall back to another source only when it does not know" in {
    var asked = 0
    def live = { asked += 1; Answer.Known(Seq(7)) }
    thePoint {
      Answer.Known(Nil).orElse(live) shouldBe Answer.Known(Nil)
      asked shouldBe 0
      (Answer.Unknown: Answer[Seq[Int]]).orElse(live) shouldBe Answer.Known(Seq(7))
    }
  }

  it should "be known as a whole only when every part is" in {
    thePoint {
      Answer.sequence(Seq(Answer.Known(1), Answer.Known(2))) shouldBe Answer.Known(Seq(1, 2))
      Answer.sequence(Seq(Answer.Known(1), Answer.Unknown)) shouldBe Answer.Unknown
      Answer.sequence(Seq.empty[Answer[Int]]) shouldBe Answer.Known(Nil)
    }
  }

  it should "tell a failure for good from a question not answered yet" in {
    thePoint {
      (Answer.Failed: Answer[Int]).map(_ * 3) shouldBe Answer.Failed
      (Answer.Failed: Answer[Int]).flatMap(v => Answer.Known(v)) shouldBe Answer.Failed
      Answer.Failed.isAwaited shouldBe false
      Answer.Unknown.isAwaited shouldBe true
      Answer.Known(None).isAwaited shouldBe false
      Answer.Failed.isAnswered shouldBe false
      Answer.sequence(Seq(Answer.Known(1), Answer.Failed)) shouldBe Answer.Failed
      Answer.sequence(Seq(Answer.Failed, Answer.Unknown)) shouldBe Answer.Unknown
      Dependency.digest(Answer.Failed) should not be Dependency.Unanswered
      (Answer.Failed: Answer[Option[Int]]).failedAs(None) shouldBe Answer.Known(None)
      (Answer.Unknown: Answer[Option[Int]]).failedAs(None) shouldBe Answer.Unknown
      Answer.Known(Some(1)).failedAs(None) shouldBe Answer.Known(Some(1))
    }
  }

  "an attempt read" should "digest as the receipts already stored spell it, and never as a gap" in {
    thePoint {
      Dependency.digest(Dependency.AttemptMade) shouldBe Dependency.digest(Answer.Known("true"))
      Dependency.digest(Dependency.AttemptNotMade) shouldBe Dependency.digest(Answer.Known("false"))
      Seq(Dependency.AttemptMade, Dependency.AttemptNotMade).map(Dependency.digest) should not contain Dependency.Unanswered
    }
  }

  "a held value" should "be known, and nothing held a gap" in {
    thePoint {
      Some(None).toAnswer shouldBe Answer.Known(None)
      Option.empty[Int].toAnswer shouldBe Answer.Unknown
    }
  }
}
