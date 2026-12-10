package services.cinemas.common

import clients.tools.AnyMethodByUrlHttpFetch
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DetailFetchOutcomeDocumentSpec extends AnyFlatSpec with Matchers with OptionValues {

  "DetailFetchOutcome.document" should "parse a film page with the page itself as its base, so a relative link resolves" in {
    val page     = """<html><body><a href="/film/dune">Dune</a></body></html>"""
    val document = DetailFetchOutcome.document(new AnyMethodByUrlHttpFetch(_ => page), "https://kino.example/repertuar/1").value
    document.selectFirst("a").attr("abs:href") shouldBe "https://kino.example/film/dune"
  }

  it should "be none on a transient failure, as the page read is" in {
    DetailFetchOutcome.document(new AnyMethodByUrlHttpFetch(_ => throw new java.io.IOException("timeout")), "https://kino.example/x") shouldBe None
  }
}
