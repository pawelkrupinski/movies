package services.identity.agreement

import scala.collection.mutable

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.vocabulary.{Answer, Question, VoterFamily}

/** The agreement decisions that change the stage's state -- a cluster's verdict ([[ClusterVerdicts.decided]]) and a
 *  model take's correction ([[CorrectionRounds.decided]]) -- decided in rounds over what they read: each read once
 *  however many rounds they take, and what they change returned as a value, none of it made by the decision itself, so
 *  no round spends a budget or asks inline twice. */
class DecisionRoundsSpec extends AnyFlatSpec with Matchers {
  private val gap = Question.Family(VoterFamily.Filmweb, "title|dyrygent")

  /** `decide` over `answers`, each key read of them once, in rounds: what it came to, and the keys read in order. */
  private def rounds[K <: HeldAnswers.Key[?], R](answers: PartialFunction[K, Any])(decide: HeldAnswers => R): (R, Seq[K]) = {
    val read = mutable.ArrayBuffer.empty[K]
    val decided = HeldAnswers.decided[K, R] { key => read += key; answers(key) }(decide)
    (decided, read.toSeq)
  }

  private def cluster(found: Option[StoredVerdict] = None, kept: Option[ClusterWait] = None, backfillLeft: Boolean = true) =
    ClusterVerdicts.Cluster("7", Nil, 42L, found, kept, "rules-now", version = 3L, answersVersion = 3L, thisYear = 2026,
      validates = false, backfillLeft = backfillLeft)

  /** How the verdicts here weigh: neither TMDB's vote nor a fill met -- each of these decisions ends before it weighs. */
  private val weighing = ClusterVerdicts.Weighing(Seq(VoterFamily.Filmweb), _ => fail("no vote read"), (_, _) => fail("no fill read"))

  "A cluster's verdict decided under other rules" should "stand as found once the backfill budget is spent, asking it once" in {
    val found = StoredVerdict("7", 42L, Map.empty, None, rules = "rules-then")
    val (outcome, read) = rounds[VerdictKey[?], ClusterVerdicts.Outcome] { case ReceiptKeys.Unreached => Set(gap) }(
      ClusterVerdicts.decided(_, cluster(Some(found), backfillLeft = false), weighing))
    outcome shouldBe ClusterVerdicts.Outcome(Some(found), ClusterVerdicts.Changes(asked = Set(gap), backfill = true))
    read shouldBe Seq(ReceiptKeys.Unreached)
  }

  "A cluster met in a new shape" should "have its families asked inline once, over every round its decision takes, and wait on what is left" in {
    val first = Noted(Seq[Answer[FamilyVerdict]](Answer.Unknown), asked = Set(gap))
    val (outcome, read) = rounds[VerdictKey[?], ClusterVerdicts.Outcome] {
      case ResolveKeys.Verdict(VoterFamily.Filmweb) => Noted[Answer[FamilyVerdict]](Answer.Unknown, asked = Set(gap))
      case ResolveKeys.NewShape                   => true
      case ResolveKeys.FamiliesAskedInline(`first`) => first
      case ResolveKeys.AllTried(gaps) if gaps == Set(gap) => false
    }(ClusterVerdicts.decided(_, cluster(), weighing))
    read shouldBe Seq(ResolveKeys.Verdict(VoterFamily.Filmweb), ResolveKeys.NewShape, ResolveKeys.FamiliesAskedInline(first), ResolveKeys.AllTried(Set(gap)))
    outcome shouldBe ClusterVerdicts.Outcome(None, ClusterVerdicts.Changes(asked = Set(gap), resolves = 1,
      waiting = Some(Some(ClusterWait(42L, Set(gap))))))
  }

  private def take(found: Option[StoredVerdict], freshLeft: Boolean) =
    CorrectionRounds.ModelTake("correction|7", 42L, found, None, "rules-now", freshLeft)

  "A model take's correction" should "stand as last decided once the budget of fresh reads is spent, reading nothing" in {
    val standing = StoredCorrection(Some(550), Some("switched"), waiting = false)
    val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = false)))
    outcome shouldBe CorrectionRounds.Outcome(Some(standing), spendsFresh = true)
    read shouldBe empty
  }

  it should "be read afresh while the budget lasts, the correction to store returned, the budget spent by its orchestrator" in {
    val standing = StoredCorrection(Some(550), Some("switched"), waiting = false)
    val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))
    val afresh   = StoredCorrection(None, None, waiting = false)
    val first: CorrectionKeys.Read = Noted((afresh, None))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome] {
      case CorrectionKeys.ReadAfresh        => first
      case CorrectionKeys.Unasked(None) => Set.empty[Question]
    }(CorrectionRounds.decided(_, take(Some(found), freshLeft = true)))
    read shouldBe Seq(CorrectionKeys.ReadAfresh, CorrectionKeys.Unasked(None))
    outcome shouldBe CorrectionRounds.Outcome(Some(afresh), spendsFresh = true, afresh = Some(CorrectionFiling(afresh, Map.empty, None)))
  }

  // DE mirror 2026-12-03 (AgreementSearchFilingCost): a quiet tick allocated 26 MB before the productions were read in
  // rounds, 92 MB after -- each title search and record its own round, and every round parsing again every hit before it
  // for a house's banner (Broadcast.billsAProduction): half the tick. A family's searches are a round, then its records one,
  // each title parsed once a decision.
  private val works    = Seq("Aida", "Tosca", "Carmen", "Macbeth", "Otello", "Turandot", "Rigoletto", "Nabucco")
  private val houses   = Seq("The Metropolitan Opera", "Royal Opera House")
  private val families = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes, VoterFamily.Metacritic)
  private val produced: Map[VoterFamily, FamilyAnswers] = families.map(family => family -> new HeldFamilyAnswers(family,
    (for (house <- houses; work <- works) yield s"$house-$work" -> SourceRecord(
      services.identity.measures.Film(s"$house: $work", None, Nil, Some(2026), None, None, None, None))).toMap)).toMap
  private val queries = for (house <- houses; work <- works) yield s"$house: $work"

  /** The productions `queries` find among `produced`, decided in rounds: what it came to, and how many rounds it read. */
  private def productions(): (AgreementCandidates.Productions, Int) = {
    var rounds = 0
    val bills  = AgreementCandidates.billedOnce()
    val (found, _) = HeldAnswers.rounds[FamilyKeys.FamilyKey[?], AgreementCandidates.Productions] { keys =>
      rounds += 1; keys.map(key => key.readFrom(produced(key.family)))
    }(held => AgreementCandidates.productionsIn(queries, families, new FamilyKeys.Held(_, held), mutable.Set.empty, None, bills))
    (found, rounds)
  }

  "A cluster's house productions" should "be read in two rounds a family, its searches then their records, within the rounds' allocation budget" in {
    val bytes = tools.costs.AllocationMeter.median()(productions())
    info(tools.costs.PerformanceBudgets.AgreementProductionRounds.render(bytes))
    val (found, rounds) = productions()
    found.films.map(_.title).distinct.sorted shouldBe queries.sorted
    found.gaps shouldBe empty
    rounds shouldBe 2 * families.size
    tools.costs.PerformanceBudgets.AgreementProductionRounds.check(bytes)
  }
}
