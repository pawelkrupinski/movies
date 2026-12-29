package services.identity

import models.Helios
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Evidence, EvidenceNode}
import services.identity.vocabulary.{ResolverEdge, TitleDecorations}

/** A round counts the cannot-links its clusters could not keep: the pairs a cluster holds together. */
class ClusteringRoundSpec extends AnyFlatSpec with Matchers {
  private def node(title: String): EvidenceNode = {
    val l = FilmTable.listing(Helios, title)
    new EvidenceNode(Evidence.of(l, None, TitleDecorations.None), Seq(l))
  }
  private val (lalka, coraline, ida) = (node("Lalka"), node("Coraline"), node("Ida"))

  private def cannot(x: EvidenceNode, y: EvidenceNode) = ResolverEdge(x.id, y.id, must = false, tier = 0, reason = "cannot")
  private def must(x: EvidenceNode, y: EvidenceNode)   = ResolverEdge(x.id, y.id, must = true, tier = 1, reason = "must")

  "a round's violations" should "count the cannot-links whose nodes share a cluster, and no other edge" in {
    val round = Clustering.Round(Seq(cannot(lalka, coraline), cannot(lalka, ida), must(lalka, coraline)), Seq(Seq(lalka, coraline), Seq(ida)))
    round.violations shouldBe 1
  }
}
