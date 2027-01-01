package services.movies

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.Logger

/** How a write's exception, or its success, becomes the [[WriteOutcome]] a composite write chains on. */
class RepositoryWriteOutcomeSpec extends AnyFlatSpec with Matchers {

  private val logger = Logger("services.movies.RepositoryWriteOutcomeSpec")

  "A composite write" should "run its next step after a write that landed, and stop at the first that did not" in {
    var steps = List.empty[String]
    val failed = WriteOutcome.Failed("movies", "upsert", new RuntimeException("boom"))
    WriteOutcome.Written.andThen { steps ::= "second"; WriteOutcome.Written } shouldBe WriteOutcome.Written
    failed.andThen { steps ::= "never"; WriteOutcome.Written } shouldBe failed
    steps shouldBe List("second")
  }

  "A write that answers a value" should "give the value when it lands" in {
    RepositoryWrite.tried("movies", "deleteRows", "delete", RepositoryWriteMetrics.noop, logger)(3) shouldBe Right(3)
  }

  it should "be declined, not failed, when the client closed under it" in {
    val closed = new IllegalStateException("state should be: open")
    RepositoryWrite.tried("movies", "deleteRows", "delete", RepositoryWriteMetrics.noop, logger)(throw closed) shouldBe
      Left(WriteOutcome.Declined("client-closing"))
  }

  "A write with no answer" should "be Written once its body returns, and Failed when it throws" in {
    RepositoryWrite.unit("movies", "upsert", "upsert", RepositoryWriteMetrics.noop, logger)(()) shouldBe WriteOutcome.Written
    RepositoryWrite.unit("movies", "upsert", "upsert", RepositoryWriteMetrics.noop, logger)(throw new IllegalArgumentException("bad")) shouldBe
      a[WriteOutcome.Failed]
  }
}
