package services.identity

import models.{Helios, ImdbId, KinoMuza, Multikino, TmdbId, WikidataId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.ResolverDecision
import tools.ThePoint.thePoint

/** A waiting take of no film of a cluster not settled since boot keeps each listing on the film the store shows it on
 *  ([[BlankHolds]]); everything else is served as decided. */
class BlankHoldsSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val (muza, multikino, helios) = (listing(KinoMuza, "Lalka").key, listing(Multikino, "Lalka").key, listing(Helios, "Lalka").key)
  private def take(film: Option[Int], members: models.ListingKey*) =
    ResolverDecision(members, film.map(TmdbId(_)), 0.9, ResolverDecision.Basis.OwnMatch, Seq("because"))()
  private val shown = Map(muza -> BlankHolds.Shown(Some(TmdbId(501)), None), multikino -> BlankHolds.Shown(Some(TmdbId(501)), None))

  "A waiting take of no film" should "keep each listing on the film the store shows, a listing on none staying on none" in {
    val waiting = take(None, muza, multikino, helios)
    thePoint {
      BlankHolds.held(Seq(waiting), _ => true, shown.get).map(d => (d.members.toSet, d.film)).toSet shouldBe
        Set((Set(muza, multikino), Some(501)), (Set(helios), None))
    }
  }

  it should "be served as it is when its cluster has settled since boot, or when the store shows its listings on no film" in {
    val waiting = take(None, muza, multikino)
    thePoint {
      BlankHolds.held(Seq(waiting), _ => false, shown.get).head shouldBe theSameInstanceAs (waiting)
      BlankHolds.held(Seq(waiting), _ => true, _ => None).head shouldBe theSameInstanceAs (waiting)
    }
  }

  "A take of a film" should "be served as decided, another film included" in {
    val other = take(Some(601), muza, multikino)
    thePoint {
      BlankHolds.held(Seq(other), _ => true, shown.get).head shouldBe theSameInstanceAs (other)
    }
  }

  // US "Parkway Drive: Home" (drift slice parkway-drive-home-2abd6734): taken as IMDb's tt47657111, no TMDB film; at a
  // rules deploy its cluster waits, and its listings were written none until it settled again
  "A waiting take of no film over a fallback film" should "keep its listings on the fallback the store's record links" in {
    val imdb    = BlankHolds.shownOn(None, Some(models.MovieRecord(imdbId = Some(ImdbId("tt47657111")))))
    thePoint {
      imdb shouldBe Some(BlankHolds.Shown(None, Some(ResolverDecision.Fallback("imdb", "tt47657111", 1.0))))
      BlankHolds.held(Seq(take(None, muza)), _ => true, _ => imdb).map(d => (d.film, d.fallback.map(_.id))) shouldBe Seq((None, Some("tt47657111")))
      BlankHolds.shownOn(None, Some(models.MovieRecord(wikidataId = Some(WikidataId("Q1"))))).flatMap(_.fallback).map(_.source) shouldBe Some("wikidata")
      BlankHolds.shownOn(Some(TmdbId(7)), Some(models.MovieRecord(imdbId = Some(ImdbId("tt1"))))) shouldBe Some(BlankHolds.Shown(Some(TmdbId(7)), None))
      BlankHolds.shownOn(None, Some(models.MovieRecord())) shouldBe None
      BlankHolds.shownOn(None, None) shouldBe None
    }
  }
}
