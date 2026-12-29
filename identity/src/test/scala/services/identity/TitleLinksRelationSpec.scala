package services.identity

import models.Helios
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Evidence, EvidenceNode}
import services.identity.vocabulary.{PinConstraints, TitleDecorations}
import services.movies.SingleCountryNormalizer

/** What a node's title says about itself and about another node: its delimited segments, and whether two titles must-link. */
class TitleLinksRelationSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val links      = new TitleLinks(normalizer, PinConstraints(Nil), _ => false, _ => false)

  private def node(title: String): EvidenceNode = {
    val l = FilmTable.listing(Helios, title)
    new EvidenceNode(Evidence.of(l, None, TitleDecorations.None), Seq(l))
  }

  "a node's segments" should "hold the delimited pieces of its title" in {
    links.segmentsOf(node("Coraline - Sensory Friendly Screening")) should not be empty
  }

  "two nodes" should "be title-linked when they spell one title, and not when they spell two" in {
    links.titleLinked(node("Lalka"), node("Lalka")) shouldBe true
    links.titleLinked(node("Lalka"), node("Coraline")) shouldBe false
  }
}
