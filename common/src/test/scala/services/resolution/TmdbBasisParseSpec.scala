package services.resolution

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A stored basis reads back as the strength it was written with; a value nobody recognises (or a row from before the field) is unknown. */
class TmdbBasisParseSpec extends AnyFlatSpec with Matchers {

  "A stored TMDB basis" should "parse back to each basis it was written from" in {
    TmdbBasis.values.toSeq.map(basis => TmdbBasis.parse(basis.toString)) shouldBe TmdbBasis.values.toSeq.map(Some(_))
  }

  it should "be unknown when the name is not one of ours" in {
    TmdbBasis.parse("Guessed") shouldBe None
    TmdbBasis.parse("") shouldBe None
  }

  "The bases" should "rank from a bare title search up to an exact external id" in {
    TmdbBasis.values.toSeq.sortBy(_.rank) shouldBe Seq(TmdbBasis.TitleOnly, TmdbBasis.YearScoped, TmdbBasis.DirectorWalk, TmdbBasis.ExternalId)
  }
}
