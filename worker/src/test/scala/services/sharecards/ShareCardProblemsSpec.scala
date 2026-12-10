package services.sharecards

import models.CardId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the audit finds wrong with a document's share-card pointer, from the file's version on disk alone. */
class ShareCardProblemsSpec extends AnyFlatSpec with Matchers {
  private val own = ShareCardFile.name(CardId("f1"))

  "A pointer" should "be fine when its file is on disk at the version it names" in {
    ShareCardAudit.problemsOf(CardId("f1"), s"$own?v=abc", Some("abc")) shouldBe Nil
  }

  it should "be reported when the file is missing" in {
    ShareCardAudit.problemsOf(CardId("f1"), s"$own?v=abc", None) shouldBe Seq(s"$own?v=abc: no such file")
  }

  it should "be reported when the file on disk is another version" in {
    ShareCardAudit.problemsOf(CardId("f1"), s"$own?v=abc", Some("xyz")) shouldBe Seq(s"$own?v=abc: the file on disk is version xyz")
  }

  it should "be reported when it names another film's file" in {
    val other = ShareCardFile.name(CardId("f2"))
    ShareCardAudit.problemsOf(CardId("f1"), s"$other?v=abc", Some("abc")) shouldBe Seq(s"$other?v=abc names another film's file")
  }
}
