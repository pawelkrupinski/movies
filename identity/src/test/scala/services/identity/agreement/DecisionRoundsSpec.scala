package services.identity.agreement

import scala.collection.mutable

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}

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

  "A cluster met in a new shape" should "have its families asked inline once, over every round its decision takes, their verdicts read again after it, and wait on what is left" in {
    val unknown = Noted[Answer[FamilyVerdict]](Answer.Unknown, asked = Set(gap))
    val (outcome, read) = rounds[HeldAnswers.Key[?], ClusterVerdicts.Outcome] {
      case ResolveKeys.Verdict(VoterFamily.Filmweb) => unknown
      case ResolveKeys.NewShape                   => true
      case InlineAsker.Asked(0, next) if next == Set(gap) => true
      case HeldAnswers.AfterRound(ResolveKeys.Verdict(VoterFamily.Filmweb), 1) => unknown   // asked, not answered
      case HeldAnswers.AfterRound(HeldAnswers.AllTried(gaps), 1) if gaps == Set(gap) => false   // the memory's say, read after the ask
    }(ClusterVerdicts.decided(_, cluster(), weighing))
    read shouldBe Seq(ResolveKeys.Verdict(VoterFamily.Filmweb), ResolveKeys.NewShape, InlineAsker.Asked(0, Set(gap)),
      HeldAnswers.AfterRound(ResolveKeys.Verdict(VoterFamily.Filmweb), 1), HeldAnswers.AfterRound(HeldAnswers.AllTried(Set(gap)), 1))
    outcome shouldBe ClusterVerdicts.Outcome(None, ClusterVerdicts.Changes(asked = Set(gap), resolves = 1,
      waiting = Some(Some(ClusterWait(42L, Set(gap))))))
  }

  private def take(found: Option[StoredVerdict], freshLeft: Boolean) =
    CorrectionRounds.ModelTake("correction|7", 42L, found, None, "rules-now", freshLeft)

  "A model take's correction" should "stand as last decided once the budget of fresh reads is spent, reading nothing" in {
    val standing = StoredCorrection(Some(550), Some("switched"), waiting = false)
    val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = false), _ => fail("not read afresh")))
    outcome shouldBe CorrectionRounds.Outcome(Some(standing), spendsFresh = true)
    read shouldBe empty
  }

  it should "be read afresh while the budget lasts, the correction to store returned, the budget spent by its orchestrator" in {
    val standing = StoredCorrection(Some(550), Some("switched"), waiting = false)
    val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))
    val afresh   = StoredCorrection(None, None, waiting = false)
    val first: CorrectionKeys.Read = Noted((afresh, None))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = true), _ => first))
    read shouldBe empty
    outcome shouldBe CorrectionRounds.Outcome(Some(afresh), spendsFresh = true, afresh = Some(CorrectionFiling(afresh, Map.empty, None)))
  }

  it should "stand as stored, waiting, while its wait's gaps are untried: the gaps one key, read in one round" in {
    val waiting = StoredCorrection(Some(550), Some("switched"), waiting = true)
    val found   = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-now", correction = Some(waiting))
    val gaps    = Set[Question](gap, Question.Family(VoterFamily.Imdb, "title|dyrygent"))
    val (outcome, read) = rounds[HeldAnswers.Key[?], CorrectionRounds.Outcome] {
      case HeldAnswers.AllTried(`gaps`) => false
      case CorrectionKeys.Clean         => true
    }(CorrectionRounds.decided(_, take(Some(found), freshLeft = true).copy(waiting = Some(ClusterWait(42L, gaps))), _ => fail("not read afresh")))
    outcome shouldBe CorrectionRounds.Outcome(Some(waiting))
    // a key for the set, not one a question: every quiet tick asks it of each waiting take
    read shouldBe Seq(HeldAnswers.AllTried(gaps), CorrectionKeys.Clean)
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

  // stage 4b's fold of the inline ask into the correction's own rounds: before, the ask read the whole correction again
  // of its source -- TMDB's records, the posters, the candidates -- though an ask asks only the families
  "A model take's correction met in a new shape" should "ask inline in its own rounds, reading again after each only what an ask can change" in {
    val record  = HeldLookups.Record(Dependency.Via.Tmdb, 550)
    val verdict = CorrectionKeySource.Verdict(Nil, VoterFamily.Filmweb)
    // the reading: TMDB's record of the take, then Filmweb's verdict -- waiting on its search while that is unknown
    def reading(held: HeldAnswers): CorrectionKeys.Read = {
      held(record)
      val waiting = held(verdict).value == Answer.Unknown
      Noted((StoredCorrection(None, None, waiting), Option.when(waiting)(Set[Question](gap))))
    }
    val (outcome, read) = rounds[HeldAnswers.Key[?], CorrectionRounds.Outcome] {
      case `record`                                                => Answer.Known(None)
      case `verdict`                                               => Noted[Answer[FamilyVerdict]](Answer.Unknown)
      case HeldAnswers.Tried(`gap`)                                => false
      case CorrectionKeys.NewShape                                 => true
      case InlineAsker.Asked(0, next) if next == Set(gap)          => true
      case HeldAnswers.AfterRound(`verdict`, 1)                    => Noted[Answer[FamilyVerdict]](Answer.Unknown)
      case HeldAnswers.AfterRound(HeldAnswers.Tried(`gap`), 1)     => true   // asked, not answered: nothing left to ask
    }(CorrectionRounds.decided(_, take(None, freshLeft = true), reading))
    // TMDB's record read once; the families' verdict and the memory's say read again after the round, the ask made once
    read shouldBe Seq(record, verdict, HeldAnswers.Tried(gap), CorrectionKeys.NewShape, InlineAsker.Asked(0, Set(gap)),
      HeldAnswers.AfterRound(verdict, 1), HeldAnswers.AfterRound(HeldAnswers.Tried(gap), 1))
    val waiting = StoredCorrection(None, None, waiting = true)
    outcome shouldBe CorrectionRounds.Outcome(Some(waiting), afresh = Some(CorrectionFiling(waiting, Map.empty, Some(ClusterWait(42L, Set(gap))))))
  }
}
