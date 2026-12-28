package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{DecisionTrace, Resolution, ResolverDecision}
import services.identity.measures.DecisionTrace.{Node, Veto}
import services.identity.measures.ResolverDecision.Basis

/** A decision's own accessors, what of its trace a stage after the model keeps, and which bases are a match. */
class ResolverDecisionKeptSpec extends AnyFlatSpec with Matchers with NumberedListings {
  private def decision(members: Seq[models.ListingKey], film: Option[TmdbId] = None, trace: DecisionTrace = DecisionTrace.Empty) =
    ResolverDecision(members, film, 0.9, if film.isDefined then Basis.OwnMatch else Basis.NoCandidate, Nil)(trace)

  "a decision" should "name its first member, and refuse to be one that decides no listing" in {
    decision(Seq(l(2), l(1))).firstMember shouldBe l(2)
    the[IllegalStateException] thrownBy decision(Nil).firstMember should have message "a resolver decision decides at least one listing"
  }

  it should "name the TMDB film it took as its id" in {
    decision(Seq(l(1)), Some(TmdbId(5))).tmdbId shouldBe Some(TmdbId(5))
    decision(Seq(l(1))).tmdbId shouldBe None
  }

  "a basis" should "be a match when a film was taken, by a rule, a pool, an agreement, a fill or a correction" in {
    val matched = Basis.values.filter(_.matched).toSet
    matched shouldBe Set(Basis.Pinned, Basis.OwnMatch, Basis.PooledMatch, Basis.Agreed, Basis.Poster, Basis.Broadcast, Basis.Filled, Basis.Catalogue, Basis.Corrected)
    Basis.values.filterNot(_.matched).toSet should contain allOf (Basis.NoCandidate, Basis.Withdrawn, Basis.Event)
  }

  "a resolution" should "partition the listings as its decisions do" in {
    val resolution = Resolution(Seq(decision(Seq(l(1), l(2))), decision(Seq(l(3)))), 3, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty)
    resolution.partition shouldBe Set(set(1, 2), set(3))
  }

  "the trace a decision keeps" should "hold of a no-match the rules its nodes accepted by and its pooled rule, and nothing of a match or of members decided apart" in {
    val accepted = Node(Some("title-year"), Nil, Nil, candidate = Some(TmdbId(9)), score = Some(0.8))
    val unmatched = DecisionTrace(Some("pooled-rule"), None, Map(l(1) -> accepted, l(2) -> Node(None, Nil, Nil)))
    DecisionTrace.kept(decision(Seq(l(1), l(2)), trace = unmatched)) shouldBe
      DecisionTrace(Some("pooled-rule"), None, Map(l(1) -> Node(Some("title-year"), Nil, Nil, candidate = Some(TmdbId(9)))))
    DecisionTrace.kept(decision(Seq(l(1)), Some(TmdbId(9)), unmatched)) shouldBe DecisionTrace.Empty
    DecisionTrace.kept(decision(Seq(l(1)), trace = unmatched.copy(vetoed = Some(Veto(DecisionTrace.BillsBoth, None))))) shouldBe DecisionTrace.Empty
    DecisionTrace.kept(decision(Seq(l(2)), trace = DecisionTrace(None, None, Map(l(2) -> Node(None, Nil, Nil))))) shouldBe DecisionTrace.Empty
    DecisionTrace.kept(decision(Seq(l(2)), trace = DecisionTrace(Some("pooled-rule"), None, Map.empty))) shouldBe DecisionTrace(Some("pooled-rule"), None, Map.empty)
  }

  it should "come with the decision that holds it" in {
    val trace = DecisionTrace(Some("pooled-rule"), None, Map(l(1) -> Node(Some("title-year"), Nil, Nil, score = Some(0.8))))
    decision(Seq(l(1)), trace = trace).withTraceKept.trace shouldBe DecisionTrace(Some("pooled-rule"), None, Map(l(1) -> Node(Some("title-year"), Nil, Nil)))
  }
}
