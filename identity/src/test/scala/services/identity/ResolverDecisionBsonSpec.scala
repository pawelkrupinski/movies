package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.{ListingKey, TmdbId}
import services.identity.vocabulary.{CandidateQuery, Question, VoterFamily}
import services.identity.measures.{DecisionTrace, ResolverDecision, TakeOutcome}
import ratchets.testsupport.ThePoint.thePoint

/** A decision reads back from its stored family as it was decided — its fallback film and unanswered questions too: a
 *  restart's model projects the stored decisions, and a fallback lost on the way would drop every IMDb id it gave. */
class ResolverDecisionBsonSpec extends AnyFlatSpec with Matchers {

  private val snowLeopard: ListingKey = ListingKey.Published("Kinozentrum Frauentor", "Snow Leopard", Some(2020), Nil)

  "a stored decision" should "read back with its fallback film, best candidate and unanswered questions, and without them when it had none" in {
    val fallen = ResolverDecision(Seq(snowLeopard), None, 0.8, ResolverDecision.Basis.BelowThreshold, Seq("falls back to imdb tt13920372"),
      fallback = Some(ResolverDecision.Fallback("imdb", "tt13920372", 0.31)), leaning = Some(ResolverDecision.Leaning(TmdbId(996584), 21223152)), unanswered = 2,
      candidate = Some(ResolverDecision.Leaning(TmdbId(996584), 21223152)))()
    ResolverDecisionBson.decode(ResolverDecisionBson.encode(fallen)) shouldBe fallen
    val matched = ResolverDecision(Seq(snowLeopard), Some(TmdbId(996584)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
    ResolverDecisionBson.decode(ResolverDecisionBson.encode(matched)) shouldBe matched
    val filmweb = fallen.copy(fallback = Some(ResolverDecision.Fallback("filmweb", "10105049", 1.0, Some("Płazy. Pionierzy życia na lądzie"), Some(2023))))(DecisionTrace.Empty)
    thePoint {
      ResolverDecisionBson.decode(ResolverDecisionBson.encode(filmweb)) shouldBe filmweb
    }
  }

  it should "read back with what it awaits, each kind of question: no film yet stays Pending across a restart" in {
    val awaits = Set[Question](Question.Candidate(CandidateQuery.Title("Snow Leopard")), Question.FilmRecord(TmdbId(-181874839)),
      Question.VenuePage(snowLeopard), Question.Family(VoterFamily.values.head, "title|Snow Leopard"))
    val waiting = ResolverDecision(Seq(snowLeopard), None, 0.5, ResolverDecision.Basis.BelowThreshold, Nil, awaits = awaits)()
    waiting.outcome shouldBe TakeOutcome.Pending(awaits)
    ResolverDecisionBson.decode(ResolverDecisionBson.encode(waiting)) shouldBe waiting
    waiting.copy(awaits = Set.empty)(DecisionTrace.Empty).outcome shouldBe TakeOutcome.NoFilm(ResolverDecision.Basis.BelowThreshold)
  }

  it should "read back with each agreeing family's own id of its film" in {
    val agreed = ResolverDecision(Seq(snowLeopard), Some(TmdbId(996584)), 1.0, ResolverDecision.Basis.Agreed, Seq("imdb, metacritic, rt agree on 'Snow Leopard'"),
      agreed = Map("imdb" -> "tt13920372", "metacritic" -> "snow-leopard", "rt" -> "snow_leopard_2023"))()
    ResolverDecisionBson.decode(ResolverDecisionBson.encode(agreed)) shouldBe agreed
  }

  it should "read back with its members whose own searches found a film titled as their marathon, and store none without" in {
    val skidRow = ListingKey.Published("Kinozentrum Frauentor", "Skid Row Marathon", None, Nil)
    val titled  = ResolverDecision(Seq(skidRow, snowLeopard), None, 0.2, ResolverDecision.Basis.BelowThreshold, Nil, filmTitled = Set(skidRow))()
    ResolverDecisionBson.decode(ResolverDecisionBson.encode(titled)) shouldBe titled
    val none = titled.copy(filmTitled = Set.empty)(DecisionTrace.Empty)
    thePoint {
      ResolverDecisionBson.encode(none).containsKey("filmTitled") shouldBe false
      ResolverDecisionBson.decode(ResolverDecisionBson.encode(none)) shouldBe none
    }
  }

  it should "read a whole-number confidence and fallback probability stored as an integer, as a copier like mongosh writes 1.0" in {
    val decided = ResolverDecision(Seq(snowLeopard), None, 1.0, ResolverDecision.Basis.BelowThreshold, Nil,
      fallback = Some(ResolverDecision.Fallback("imdb", "tt13920372", 1.0)))()
    val stored = ResolverDecisionBson.encode(decided)
    stored.put("confidence", org.mongodb.scala.bson.BsonInt32(1))
    stored.getDocument("fallback").put("probability", org.mongodb.scala.bson.BsonInt32(1))
    ResolverDecisionBson.decode(stored) shouldBe decided
  }

  it should "read back the trace a no-match keeps: the rules its nodes accepted by, their candidates, and the pooled rule, by the members' place" in {
    val other   = ListingKey.Published("Kino Muza", "Snow Leopard", Some(2020), Nil)
    val members = Seq(snowLeopard, other)
    val first   = members.sorted(using ListingKey.ordering).head
    val trace   = DecisionTrace(Some("pooled-rule"), None, Map(first -> DecisionTrace.Node(Some("title-year"), Nil, Nil, candidate = Some(TmdbId(7)))))
    val kept    = ResolverDecision(members, None, 0.3, ResolverDecision.Basis.BelowThreshold, Nil)(trace)
    val stored  = ResolverDecisionBson.encode(kept)
    stored.getDocument("trace").getArray("nodes").size shouldBe 1
    ResolverDecisionBson.decode(stored).trace shouldBe trace
    ResolverDecisionBson.decode(stored).trace.nodes.keySet shouldBe Set(first)
  }

  it should "store no trace of a decision with nothing to keep, and read its trace as empty" in {
    val bare = ResolverDecision(Seq(snowLeopard), None, 0.3, ResolverDecision.Basis.BelowThreshold, Nil)()
    ResolverDecisionBson.encode(bare).get("trace").isNull shouldBe true
    ResolverDecisionBson.decode(ResolverDecisionBson.encode(bare)).trace shouldBe DecisionTrace.Empty
  }

  it should "skip a field it does not know, at the top and in a fallback or a leaning" in {
    val taken  = ResolverDecision(Seq(snowLeopard), None, 0.8, ResolverDecision.Basis.BelowThreshold, Nil,
      fallback = Some(ResolverDecision.Fallback("imdb", "tt1", 0.5)), leaning = Some(ResolverDecision.Leaning(TmdbId(5), 9)))()
    val stored = ResolverDecisionBson.encode(taken)
    stored.put("surplus", org.mongodb.scala.bson.BsonString("later"))
    stored.getDocument("fallback").put("surplus", org.mongodb.scala.bson.BsonInt32(1))
    stored.getDocument("leaning").put("surplus", org.mongodb.scala.bson.BsonInt32(1))
    ResolverDecisionBson.decode(stored) shouldBe taken
  }

  "an awaited question's stored id" should "name no question when it is of no known shape" in {
    ResolverDecisionBson.awaitedOf("x|1") shouldBe None
    ResolverDecisionBson.awaitedOf("nonsense") shouldBe None
    ResolverDecisionBson.awaitedOf("f|not-a-number") shouldBe None
  }
}
