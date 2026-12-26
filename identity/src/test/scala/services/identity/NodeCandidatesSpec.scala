package services.identity

import models.{Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

/** What a report reading why a listing took what it took prints of a focused node: its candidates, and the banners its candidates bill it under. */
class NodeCandidatesSpec extends AnyFlatSpec with Matchers {
  import FilmTable.{F, listing}

  private val normalizer = SingleCountryNormalizer.titleNormalizer

  "a candidate's line" should "say its rank and title, and name no denial, untaken reason or production it has none of" in {
    val score = NodeCandidates.CandidateScore(TmdbId(436484), "Hamlet", Some(2010), 0.5, Some(2), None, Nil, "year agrees")
    (score.denied, score.untaken, score.releasedBeside) shouldBe (false, None, None)
    score.render should (include ("rank  2") and include ("'Hamlet' (2010) — year agrees") and not include "DENIED" and not include "UNTAKEN")
    score.copy(searchRank = None, year = None, untaken = Some("an event"), productionOf = Seq("house")).render should
      (include ("rank  -") and include ("UNTAKEN (an event) house") and include ("'Hamlet' — year agrees"))
  }

  "a listing billing a work under a house's banner" should "report the banner, the house it is read as, and the contenders for it" in {
    val films   = Seq(F(436484, "National Theatre Live: Hamlet", 2010, "Nicholas Hytner", 204))
    val focused = listing(Multikino, "NT Live: Hamlet", director = Some("Nicholas Hytner"), runtime = Some(204))
    val report  = NodeCandidates.of(Seq(focused), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)(_ == focused)
    report.flatMap(_.banners) shouldBe Seq("banner 'ntlive' → no house; contenders: nationaltheatrelive (words 1, works 1)")
  }
}
