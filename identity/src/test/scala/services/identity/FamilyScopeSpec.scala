package services.identity

import models.{KinoMikro, KinoOaza}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.FilmTable.{F, listing}
import services.identity.measures.{Listing, Scored}
import services.identity.vocabulary.CatalogueId

/** What a family's scope reads of its members' sources and IMDb's suggestions, off DE "Lauras Stern" (the recording
 *  42332112286 case of `IdentityResolverCasesSpec`): two venues billing it [2004] with the original title "Laura's Star"
 *  that Cineamo copied from the film it links (1), beside a namesake (2) whose original title is the same words. */
class FamilyScopeSpec extends AnyFlatSpec with Matchers {
  private val films = Seq(F(1, "Lauras Stern", 2004, "Piet De Rycker", 77, 2.4, original = Some("Laura's Star")),
    F(2, "Lauras Stern", 2021, "Joya Thome", 77, 2.6, original = Some("Laura's Star")))
  private def laura(venue: models.Cinema): Listing =
    listing(venue, "Lauras Stern", Some(2004), runtime = Some(77)).copy(originalTitle = Some("Laura's Star"), catalogueIds = Seq(CatalogueId("cineamo", "1m")))

  private val (mikro, oaza) = (laura(KinoMikro), laura(KinoOaza))
  private val family        = new StagedFamily(Seq(mikro, oaza), films)
  private val node          = family.node(mikro)
  private val scope         = family.stages.families.scopeOf(node)
  private def byFilm(scored: Seq[Scored]): Map[Int, Scored] = scored.map(s => s.candidate.tmdbId.value -> s).toMap

  // US "NT Live: Hamlet" (VenueBacking.corroborating): two venues of one listings site's entry page are that page's one claim,
  // and never a second venue's backing of the film the page dates.
  "A node's own score" should "not count the venue backing a film by the very page the node reads it off" in {
    val flicks = "https://www.flicks.co.uk/movie/lauras-stern/"
    val (one, other) = (laura(KinoMikro).copy(catalogueIds = Nil, page = Some(flicks)), laura(KinoOaza).copy(catalogueIds = Nil, page = Some(flicks)))
    val paged  = new StagedFamily(Seq(one, other), films)
    thePoint { byFilm(paged.stages.families.scopeOf(paged.node(one)).of(paged.node(one)))(1).number("venues.corroborating") shouldBe Some(0.0) }
  }

  it should "carry each film's place among IMDb's suggestions for its titles, alone and pooled" in {
    byFilm(scope.of(node)).view.mapValues(_.imdb).toMap shouldBe Map(1 -> Some(Scored.ImdbPlace(1, 2)), 2 -> Some(Scored.ImdbPlace(2, 2)))
    thePoint { byFilm(scope.pooled(Seq(node))).view.mapValues(_.imdb).toMap shouldBe Map(1 -> Some(Scored.ImdbPlace(1, 2)), 2 -> Some(Scored.ImdbPlace(2, 2))) }
  }

  "A cluster's pooled score" should "read a feed's copied original title as its linked film's alone, a node's own score as stated" in {
    byFilm(scope.of(node))(2).category("originalTitle") shouldBe Some("match")
    byFilm(scope.pooled(Seq(node))).view.mapValues(_.category("originalTitle")).toMap shouldBe Map(1 -> Some("match"), 2 -> None)
    thePoint { byFilm(scope.pooled(Seq(node)))(2).category("title") shouldBe Some("exact") }
  }
}
