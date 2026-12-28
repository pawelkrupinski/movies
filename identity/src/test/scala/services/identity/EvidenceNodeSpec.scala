package services.identity

import services.identity.measures.{Evidence, EvidenceNode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.TitleDecorations

/** A node is the listings sharing one evidence, named in an explanation by its title, its stated year and its directors. */
class EvidenceNodeSpec extends AnyFlatSpec with Matchers {
  private def node(year: Option[Int], director: Option[String]) = {
    val listing = FilmTable.listing(models.Multikino, "Lalka", year, director)
    new EvidenceNode(Evidence.of(listing, None, TitleDecorations.None), Seq(listing, listing))
  }

  "a node's name" should "be its title alone when it states no year and no director" in {
    node(None, None).name shouldBe "'Lalka'"
  }

  it should "bracket the year it states and brace its directors" in {
    node(Some(1968), Some("Wojciech Has")).name shouldBe "'Lalka' [1968] {Wojciech Has}"
    node(None, Some("Wojciech Has")).label shouldBe "'Lalka' {Wojciech Has} ×2"
  }

  "a node of no listing" should "be refused: a node is the listings sharing an evidence, at least one" in {
    val evidence = Evidence.of(FilmTable.listing(models.Multikino, "Lalka"), None, TitleDecorations.None)
    intercept[IllegalStateException](new EvidenceNode(evidence, Nil)).getMessage should include("at least one")
  }
}
