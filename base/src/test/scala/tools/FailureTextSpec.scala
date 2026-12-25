package tools

import java.io.IOException

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A failure's text is never null: its message, else its class name. */
class FailureTextSpec extends AnyFlatSpec with Matchers {
  "FailureText" should "be the failure's message when it has one" in {
    FailureText.of(new IOException("connection reset")) shouldBe "connection reset"
  }

  it should "be the failure's class name when its message is null or empty" in {
    FailureText.of(new IOException()) shouldBe "java.io.IOException"
    FailureText.of(new IllegalStateException("")) shouldBe "java.lang.IllegalStateException"
  }
}
