package services.identity

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{DecisionTrace, IdentityMeasures, ResolverDecision}
import services.identity.vocabulary.RuleId
import ratchets.testsupport.ThePoint.thePoint

/** What [[ListingTrace.of]] files for each member of a family's decisions: the node's own detail when its trace has one, the
 *  decision's rules for every member, and the store seam that keeps nothing ([[IdentityTraceStore.Discard]]). */
class ListingTraceSpec extends AnyFlatSpec with Matchers {
  private val traced  = ListingKey.Published("Venue A", "Film A", None, Nil)
  private val bare    = ListingKey.Published("Venue B", "Film B", None, Nil)
  private val family  = StoredFamilyId("family-a")
  private val refusal = DecisionTrace.Refusal("favoured-calibrated", "below the rating cut", Some(TmdbId(7)), "26.6% < 40.0%")
  private val node    = DecisionTrace.Node(accepted = None, joins = Nil, apart = Nil, candidate = Some(TmdbId(7)), refusals = Seq(refusal),
    searched = Seq("title \"Film A\": 0 film(s)"), candidates = Seq("7 2.4% rank 1 'Seven'"), blocker = Some("search:found-nothing"))

  private def noFilm(trace: DecisionTrace) =
    ResolverDecision(Seq(traced, bare), None, 0.0, ResolverDecision.Basis.NoCandidate, Seq("none"))(trace)
  private def filmed(trace: DecisionTrace) =
    ResolverDecision(Seq(traced, bare), Some(TmdbId(7)), 0.9, ResolverDecision.Basis.OwnMatch, Seq("own"))(trace)
  private def familyOf(decision: ResolverDecision) = IdentityResolver.RegionFamily(Set(traced, bare), Seq(decision), Set.empty, Set.empty,
    decision.film.toSet, CorpusContext.Reads(Set.empty, Set.empty, Set.empty, Set.empty, Set.empty, Set.empty), Map.empty)

  "a listing's trace" should "carry its node's candidate, refusals, searches, candidates and blocker, and the title rules its title took" in {
    val traces = ListingTrace.of(family, familyOf(noFilm(DecisionTrace(None, None, Map(traced -> node)))), key => if key == traced then Seq("title:xtra") else Nil)
    val own    = traces.find(_.listing == traced).get
    thePoint {
      own shouldBe ListingTrace(traced, family, None, "NoCandidate", Seq(refusal.ruleId, RuleId("title:xtra")), None, Nil, Some(TmdbId(7)),
        Seq(refusal), Seq("title \"Film A\": 0 film(s)"), Seq("7 2.4% rank 1 'Seven'"), Some("search:found-nothing"))
    }
  }

  it should "file a member the trace has no node for as pooled with no film, with nothing of its own" in {
    val traces = ListingTrace.of(family, familyOf(noFilm(DecisionTrace(None, None, Map(traced -> node)))), _ => Nil)
    traces.find(_.listing == bare).get shouldBe ListingTrace(bare, family, None, "NoCandidate", Nil, None, blocker = Some("pooled:no-film"))
  }

  it should "carry no blocker for a member whose decision took a film, and the veto naming the member that denied the cluster's best film" in {
    val trace  = DecisionTrace(None, Some(DecisionTrace.Veto("wrong director", Some("Venue A"))), Map(traced -> node))
    val traces = ListingTrace.of(family, familyOf(filmed(trace)), _ => Nil)
    thePoint {
      traces.map(t => (t.listing, t.film, t.blocker, t.vetoedBy)) shouldBe
        Seq((traced, Some(TmdbId(7)), None, Some("Venue A")), (bare, Some(TmdbId(7)), None, Some("Venue A")))
    }
  }

  it should "carry the evidence the calibration weighs a node's measures by, when it is given one" in {
    val calibration = IdentityCalibration.resolver
    val traces      = ListingTrace.of(family, familyOf(noFilm(DecisionTrace(None, None, Map(traced -> node)))), _ => Nil, Some(calibration))
    thePoint {
      traces.find(_.listing == traced).get.evidence shouldBe calibration.evidence(IdentityMeasures.ListingFilm, node.measures)
    }
  }

  "the discarding trace store" should "keep nothing, build nothing and close without effect" in {
    var built = 0
    IdentityTraceStore.Discard.replace(Set(family), Seq(FamilyTraces(family, () => { built += 1; Nil })))
    IdentityTraceStore.Discard.close()
    thePoint { built shouldBe 0 }
  }
}
