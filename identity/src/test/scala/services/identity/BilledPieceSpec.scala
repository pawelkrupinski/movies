package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Evidence, EvidenceNode, Film, Listing}
import services.identity.vocabulary.TitleDecorations

/** A node's billing read as one piece beside its film ([[BilledPiece.of]]): the node itself, its first listing the one
 *  the pieces are read from, so no reading is ever asked of an empty billing. */
class BilledPieceSpec extends AnyFlatSpec with Matchers {
  private val sisterAct = Film("Sister Act", year = Some(1992))
  private def node(listings: Listing*): EvidenceNode =
    new EvidenceNode(Evidence.of(listings.head, None, TitleDecorations.None), listings)

  "a node billing an amateur company's staging" should "read the company beside the film as a staging" in {
    val company = node(FilmTable.listing(models.KinoMuza, "SISTER ACT - NORTHALLERTON MUSICAL THEATRE COMPANY"))
    val measures = BilledPiece.measuresOf(company.evidence, sisterAct, company.country)
    BilledPiece.of(company, sisterAct, None, measures, corroborated = 0, _ => false, _ => Nil).map(_.staging) shouldBe Some(true)
  }

  "a node billing the film by its title alone" should "read no piece beside it" in {
    val plain = node(FilmTable.listing(models.KinoMuza, "Sister Act"))
    BilledPiece.of(plain, sisterAct, None, BilledPiece.measuresOf(plain.evidence, sisterAct, plain.country), 0, _ => false, _ => Nil) shouldBe None
  }
}
