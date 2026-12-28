package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.JsObject

/** [[FilmTagPills.rows]] held to the vectors iOS's and Android's `FilmTagPills` tests read too
 *  (`test/resources/format-tag-pills.json`), so the three clients offer the same pill rows. The vectors' selections
 *  are held by `PageJsBehaviourSpec`, which drives the page's own filter. */
class FilmTagPillsSpec extends AnyFlatSpec with Matchers {

  private val table = SlotFormatVectors.table("format-tag-pills.json")

  "FilmTagPills" should "offer Poznan's rows on a real film page: Multikino's unmarked 2D is NAP" in {
    val film = SlotFormatVectors.film(Seq("2D DUB", "2D", "3D NAP"), java.time.LocalDate.of(2026, 12, 22))
    FilmTagPills.rows(film, models.Country.Poland).map(r => (r.kind, r.tokens)) shouldBe
      List(TagKind.Dimension -> List("2D", "3D"), TagKind.Version -> List("DUB", "NAP"))
  }

  it should "sort tokens into the kinds the shared vectors name, in their order" in {
    FilmTagPills.ScreenTokens shouldBe (table \ "screenTokens").as[Set[String]]
    FilmTagPills.AccessTokens shouldBe (table \ "accessTokens").as[Set[String]]
    FilmFormat.DimensionTokens shouldBe (table \ "dimensionTokens").as[Set[String]]
    TagKind.values.map(_.key).toList shouldBe (table \ "kindOrder").as[List[String]]
  }

  it should "imply the version in exactly the countries the shared vectors do" in {
    models.Country.all.flatMap(c => c.impliedVersionToken.map(c.code -> _)).toMap shouldBe
      (table \ "impliedVersions").as[Map[String, String]]
  }

  for row <- (table \ "cases").as[Seq[JsObject]] do {
    val name = (row \ "name").as[String]
    it should s"offer the rows the shared vectors say: $name" in {
      val expected = (row \ "rows").as[Seq[JsObject]].map(r => ((r \ "kind").as[String], (r \ "tokens").as[List[String]]))
      val implied  = (row \ "country").asOpt[String].flatMap(c => (table \ "impliedVersions" \ c).asOpt[String])
      val formats  = (row \ "formats").as[Seq[String]].map(_.split(' ').toSeq.filter(_.nonEmpty))
      FilmTagPills.rows(formats, implied).map(r => (r.kind.key, r.tokens)) shouldBe expected
    }
  }
}
