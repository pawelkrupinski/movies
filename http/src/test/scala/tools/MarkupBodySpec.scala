package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MarkupBodySpec extends AnyFlatSpec with Matchers {
  "unexpectedForJson" should "hold a markup content type or a body leading with markup against a JSON read" in {
    MarkupBody.unexpectedForJson(HttpReply("""{"a":1}""", Some("text/html"))) shouldBe true
    MarkupBody.unexpectedForJson(HttpReply("""{"a":1}""", Some("Text/HTML; charset=utf-8"))) shouldBe true
    MarkupBody.unexpectedForJson(HttpReply("""{"a":1}""", Some("application/xhtml+xml"))) shouldBe true
    MarkupBody.unexpectedForJson(HttpReply("﻿ <html>", Some("application/json"))) shouldBe true
    MarkupBody.unexpectedForJson(HttpReply("<html>")) shouldBe true
  }

  it should "let JSON through whatever else the type is, and when it is missing" in {
    Seq(None, Some("application/json"), Some("application/problem+json"), Some("text/plain"), Some("application/octet-stream"))
      .foreach(contentType => MarkupBody.unexpectedForJson(HttpReply("""{"a":1}""", contentType)) shouldBe false)
  }
}
