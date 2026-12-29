package services.identity

import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.CatalogueId
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** The cannot-links two nodes' sources draw ([[SourceCannotLinks]]), read off resolver decisions: how a cluster was joined. */
class SourceCannotLinksSpec extends AnyFlatSpec with Matchers {
  import FilmTable.{F, listing}
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private def fed(l: Listing, id: String) = l.copy(catalogueIds = Seq(CatalogueId("cineamo", id)))

  // DE Neues Arena's "IN THE MOOD FOR LOVE", Cineamo-linked to a 31-minute 2015 short (646676m), is Wong Kar-wai's film
  // beside Kino im DFF's 843m: its own year, director and running time rate the link's film below the other's, so the two
  // links keep nothing apart and the title joins them.
  private val films = Seq(F(843, "In the Mood for Love", 2000, "Wong Kar-wai", 98, 20.0),
    F(646676, "In the Mood for Love", 2015, "Someone Else", 31, 1.0))

  "Two feed links to two namesakes, one of them its own evidence rates below the other's" should "not keep the two apart: the title joins them" in {
    val short = fed(listing(Multikino, "IN THE MOOD FOR LOVE", Some(2000), Some("Wong Kar-wai"), Some(98)), "646676m")
    val wong  = fed(listing(KinoMuza, "IN THE MOOD FOR LOVE"), "843m")
    val r     = IdentityResolver.resolve(Seq(short, wong), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    thePoint {
      r.decisionOf(short.key).explanation.exists(_.contains("joined by same-title")) shouldBe true
    }
  }
}
