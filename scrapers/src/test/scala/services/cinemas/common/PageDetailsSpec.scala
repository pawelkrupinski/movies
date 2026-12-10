package services.cinemas.common

import clients.tools.AnyMethodByUrlHttpFetch
import models.{Cinema, KinoPionier}
import org.jsoup.nodes.Document
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.HttpFetch

class PageDetailsSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val Page = """<html><body><h1>Dune</h1></body></html>"""

  private class TextClient(override protected val http: HttpFetch) extends PageDetails {
    val cinema: Cinema                                = KinoPionier
    val detailGroup: String                           = "text"
    protected def detailParser: String => FilmDetail  = html => FilmDetail(synopsis = Some(html.length.toString))
  }

  private class DocumentClient(override protected val http: HttpFetch) extends DocumentDetails {
    val cinema: Cinema                                  = KinoPionier
    val detailGroup: String                             = "document"
    protected def detailParser: Document => FilmDetail  = document => FilmDetail(synopsis = Some(document.selectFirst("h1").text))
  }

  "PageDetails" should "hand the page it read to its parser" in {
    new TextClient(new AnyMethodByUrlHttpFetch(_ => Page)).fetchFilmDetail("https://k.example/1").value.synopsis shouldBe Some(Page.length.toString)
  }

  it should "be none on a transient failure, so the task retries" in {
    new TextClient(new AnyMethodByUrlHttpFetch(_ => throw new java.io.IOException("timeout"))).fetchFilmDetail("https://k.example/1") shouldBe None
  }

  "DocumentDetails" should "hand the page it read, parsed, to its parser" in {
    new DocumentClient(new AnyMethodByUrlHttpFetch(_ => Page)).fetchFilmDetail("https://k.example/1").value.synopsis shouldBe Some("Dune")
  }

  it should "be none on a transient failure, so the task retries" in {
    new DocumentClient(new AnyMethodByUrlHttpFetch(_ => throw new java.io.IOException("timeout"))).fetchFilmDetail("https://k.example/1") shouldBe None
  }
}
