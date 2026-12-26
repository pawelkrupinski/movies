package services.identity

import models.Helios
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Evidence, EvidenceNode}
import services.identity.vocabulary.{PinConstraints, ScreeningDays, TitleDecorations}
import services.movies.SingleCountryNormalizer
import java.time.LocalDate

/** A node's family keys, each told with the reason it has it, and the pieces of its title it blocks under none. */
class TitleLinksKeyedSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer

  private def keyed(title: String, wholes: Set[String] = Set.empty, original: Option[String] = None) = {
    val l    = FilmTable.listing(Helios, title).copy(originalTitle = original)
    val node = new EvidenceNode(Evidence.of(l, None, TitleDecorations.None), Seq(l))
    TitleLinks.keyed(node, normalizer, PinConstraints(Nil), wholes.map(normalizer.sanitize), _ => false)
  }
  private def reasons(keyed: TitleLinks.Keyed): Map[String, String] = keyed.kept.toMap

  "a node's keys" should "tell its title and its original title" in {
    val told = reasons(keyed("Lalka", original = Some("The Doll")))
    told("t:" + normalizer.sanitize("Lalka")) shouldBe "its title"
    told("t:" + normalizer.sanitize("The Doll")) shouldBe "its original title"
  }

  it should "tell a piece of its title that a listing carries whole, and one beside no work, kept as the work" in {
    val withWork = reasons(keyed("Coraline - Sensory Friendly Screening", wholes = Set("Coraline")))
    withWork("t:" + normalizer.sanitize("Coraline")) shouldBe "a piece of its title that a listing carries whole"
    val beside = reasons(keyed("RBO Cinema Season 2026-27: Così fan tutte"))
    beside("t:" + normalizer.sanitize("Così fan tutte")) shouldBe "a piece of its title beside no work (kept as the work)"
  }

  it should "tell a banner it drops, with the work it stands beside" in {
    val dropped = keyed("Coraline - Sensory Friendly Screening", wholes = Set("Coraline")).dropped.toMap
    dropped("'Sensory Friendly Screening'") should include("banner beside the work")
  }

  it should "tell the stage house's relay it bills" in {
    val l    = FilmTable.listing(Helios, "Met Opera 2026-27: Macbeth").copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 11, 7))))
    val node = new EvidenceNode(Evidence.of(l, None, TitleDecorations.resolver), Seq(l))
    val told = reasons(TitleLinks.keyed(node, normalizer, PinConstraints(Nil), _ => false, _ => false))
    told.collect { case (key, why) if key.startsWith("r:") => why }.toSet shouldBe
      Set("the stage house's relay of a work in a season it bills")
  }
}
