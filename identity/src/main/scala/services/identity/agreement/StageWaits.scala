package services.identity.agreement

import scala.collection.concurrent.TrieMap

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.{ResolverDecision, WaitingOn}
import services.identity.vocabulary.{Dependency, Question}

/** What the stage waits on, cluster by cluster, as the last [[AgreementStage.apply]] left it: the waits it keeps —
 *  `waiting` (a cluster's families' questions or its fill's TMDB answers), `takeWaits` (an agreed take pending on its
 *  posters or finds) and `correctionWaits` (a model take's correction's questions), written by the applying thread — and
 *  what a decision comes to while they stand ([[waitingOn]], [[outcomeOf]]), read from any thread. The stage owns the
 *  maps and decides what goes in them; this reads them, beside the previous takes standing meanwhile (`standingTakes`)
 *  and the verdicts kept (`held`, by key: read only once something asks, loading them being the first apply's), each
 *  cluster named by `keyOf` ([[ClusterKeys.keyOf]]). */
final class StageWaits(waiting: TrieMap[String, ClusterWait], takeWaits: TrieMap[String, ClusterWait],
                       correctionWaits: TrieMap[String, ClusterWait], keyOf: ResolverDecision => String,
                       standingTakes: StandingTakes, digested: java.util.IdentityHashMap[ResolverDecision, AgreementEvidence.Cluster],
                       held: String => Option[StoredVerdict], checkedNow: String => Boolean, evidence: AgreementEvidence,
                       givenUp: Question => Boolean) {

  /** What `decision`'s take waits on, as the last [[AgreementStage.apply]] left it: the model's gaps, and the stage's own —
   *  its cluster's family questions or its fill's TMDB answers (`waiting`), and its take's correction's questions
   *  (`correctionWaits`). Read off the kept waits: a decision the stage does not wait on allocates nothing past its own. */
  def waitingOn(decision: ResolverDecision): WaitingOn =
    if decision.members.isEmpty then WaitingOn.model(decision)
    else {
      val id = keyOf(decision)
      // one look at a wait reads a snapshot of its own ([[AgreementSnapshot]], `triedNow`), never the apply's under way
      StageWaits.waitingOf(decision, waiting.get(id), correctionWaits.get(AgreementStage.correctionId(id)), standingTakes.holdOf(id, decision.members),
        evidence.triedNow)
    }

  /** Whether `decision`, as the last [[AgreementStage.apply]] served it, is Pending on its cluster's last settled film
   *  ([[StandingTakes.stands]]): what a waiting cluster serves every listing in it, one that joined since included. */
  def standing(decision: ResolverDecision): Boolean = decision.members.nonEmpty && standsPending(decision)

  /** A settled take is always filmed ([[StandingTakes.stands]] compares film), so a decision that stands has one. */
  private def standsPending(decision: ResolverDecision): Boolean =
    standingTakes.stands(keyOf(decision), decision) && outcomeOf(decision).isPending

  /** What `decision` comes to as the last [[AgreementStage.apply]] served it, typed: its film, or no film -- Pending while
   *  the model or the stage still waits on something ([[ResolverDecision.awaits]], [[waitingOn]]: a verdict's or a
   *  correction's questions unanswered, a fill's TMDB answers), NoFilm when nothing is. Read, never stored: the served
   *  decision stays the object the projection diffs by. */
  def outcomeOf(decision: ResolverDecision): services.identity.measures.TakeOutcome = {
    // one look at a wait reads a snapshot of its own ([[AgreementSnapshot]]), never the apply's under way.
    // Every question its verdict, its take and its correction still lack -- an attempted one too: the settle rule decides
    // without an answer whose ask failed (`tried`), but a failure in its backoff is still pending, not absent (P1). Served as
    // the stage serves it; typed as what it is. A film taken while its correction still waits is Pending too: the
    // correction may move it (the property "refine each take as answers are only filed": Lalka 1001 -> 1002)
    val stage = if decision.members.isEmpty then Set.empty[Question] else stageWaits(keyOf(decision), decision, evidence.snapshot())
    StageWaits.typed(decision, stage)
  }

  /** Every question the stage holds `decision`'s take of cluster `id` pending on ([[outcomeOf]]): a previous take's standing
   *  meanwhile ([[StandingTakes]]: what its take waits on), and what the take itself waits on ([[waitsOf]]). */
  private def stageWaits(id: String, decision: ResolverDecision, now: AgreementSnapshot): Set[Question] =
    unsettled(standingTakes.holdOf(id, decision.members).fold(Set.empty[Question])(_.waits), evidence.tried(_, now)) ++
      waitsOf(id, decision, now)

  /** What cluster `id`'s take `decision` waits on, as `now` holds the answers: its cluster's and its correction's waits and
   *  its take's waits for its shape, none settled ([[unsettled]]), a standing correction's re-reads ([[correctionRereads]]),
   *  and its settled verdict's questions none answered yet ([[settledUnanswered]]). ONE set, both for what the stage
   *  serves while a take waits ([[StandingTakes.served]], over the apply's answers) and for what it types Pending
   *  ([[outcomeOf]]): a take the stage serves as settled is never one it types Pending. A verdict stored and trusted at
   *  boot waits on the questions its receipt asked unanswered, so a restart serves it as it served it before (R1). */
  private def waitsOf(id: String, decision: ResolverDecision, now: AgreementSnapshot): Set[Question] =
    unsettled(waiting.get(id).fold(Set.empty[Question])(_.gaps) ++ correctionWaits.get(AgreementStage.correctionId(id)).fold(Set.empty[Question])(_.gaps) ++
      takeWaits.get(id).filter(w => Option(digested.get(decision)).forall(_.digest == w.listings)).fold(Set.empty[Question])(_.gaps),
      evidence.tried(_, now)) ++
      correctionRereads(id, now) ++ settledUnanswered(id, decision)

  /** [[waitsOf]] over the answers the apply under way reads: what the stage serves a cluster as while it applies
   *  ([[StandingTakes.served]]). */
  def waitsDuringApply(id: String, decision: ResolverDecision): Set[Question] = waitsOf(id, decision, evidence.answers)

  /** `gaps` without the questions SETTLED -- tried and given up on ([[givenUp]]: answered, a durable non-answer, or failed
   *  its kind's tries in a row, `QuestionPolicies.giveUpFailures`), each `tried` as the reader's answers hold it. Every
   *  wait ends: a question that will not be answered is final data, decided without, never waited on for good (R1, the
   *  owner, 2026-12-04: "make sure all waits end -- by retrying etc and failing if actually unavailable"). A correction
   *  keeps every question it asked as its wait, the attempted ones too, so one given up on held its take Pending for good
   *  (UK Prince Charles "Some Like It Hot (1959)": ten IMDb and Wikipedia searches failed for good). */
  private def unsettled(gaps: Set[Question], tried: Question => Boolean): Set[Question] =
    gaps.filterNot(question => givenUp(question) && tried(question))

  /** A correction standing unread -- the apply's budget spent, or stored and trusted at boot -- while an answer its
   *  receipt read was filed otherwise since: served as last decided, pending on its re-read (P3, a budget decides how
   *  soon, never what: PL "Lalka" stood on 1001 after a restart, its families' answers since naming 1002); and the
   *  questions it asked unanswered, not given up on: settled past, pending (P1). Only a correction the apply left
   *  unchecked is compared read by read: one it read afresh or found standing (checked at its version, `checkedNow`)
   *  reads as its receipt recorded -- the memo's index says so, its full validation counting any drift -- and comparing
   *  every kept correction's reads on every apply cost DE's quiet tick 25 -> 139 MB (2026-12-04). */
  private def correctionRereads(id: String, now: AgreementSnapshot): Set[Question] = {
    val key = AgreementStage.correctionId(id)
    held(key).fold(Set.empty[Question]) { correction =>
      val asked = correction.asked.filterNot(givenUp)
      if checkedNow(key) then asked
      else asked ++ correction.reads.iterator.collect {
        case (read, was) if evidence.readNow(read, now).exists(_ != was) => read
      }.flatMap(_.readQuestion)
    }
  }

  /** A settled verdict's questions no family answered yet, unless given up on: asked on every pass, read again once
   *  answered (PL "SEVENTEEN World Tour 'NEW_'": settled to none past a failed ask, filled by IMDb once it filed). */
  private def settledUnanswered(id: String, decision: ResolverDecision): Set[Question] =
    Option(digested.get(decision)).flatMap(d => held(id).filter(_.listings == d.digest)).fold(Set.empty[Question])(v =>
      (v.unanswered.iterator.collect { case Dependency.Answer(q) => q } ++ v.asked).filterNot(givenUp).toSet)

  /** The clusters the stage waits on now: on their families' questions or fill (`waiting`), or on their take's
   *  correction (`correctionWaits`), by cluster id. */
  def waitingClusters: Set[String] =
    waiting.keySet.toSet ++ correctionWaits.keySet.iterator.map(_.stripPrefix(AgreementStage.CorrectionPrefix))

  /** What the stage waits on for cluster `id`: its families' questions and its correction's. */
  def questionsOf(id: String): Set[Question] =
    waiting.get(id).fold(Set.empty[Question])(_.gaps) ++ correctionWaits.get(AgreementStage.correctionId(id)).fold(Set.empty[Question])(_.gaps)
}

object StageWaits {
  /** What `decision` waits on given the waits kept for its cluster (`cluster`), its correction and the take standing meanwhile
   *  (`hold`): the model's gaps alone where none, else with theirs, less every question `tried` (`tried` is read only then):
   *  asked still, the take decided without it. */
  private[agreement] def waitingOf(decision: ResolverDecision, cluster: Option[ClusterWait], correction: Option[ClusterWait],
                                   hold: Option[StandingTakes.Hold], tried: => Question => Boolean): WaitingOn =
    if cluster.isEmpty && correction.isEmpty && hold.isEmpty then WaitingOn.model(decision)
    else
      WaitingOn(
        decision.unanswered,
        (cluster.fold(Set.empty[Question])(_.gaps) ++ correction.fold(Set.empty[Question])(_.gaps) ++
          hold.fold(Set.empty[Question])(_.waits)).filterNot(tried),
        tmdb = if cluster.exists(_.blindAt.isDefined) then WaitingOn.TmdbWait.Waiting else WaitingOn.TmdbWait.NotWaiting)

  /** `decision`'s outcome with the questions the stage holds it pending on: as it stands when none, else Pending on them
   *  (a model's own awaited ones beside, for a take the model did not make). Pure: [[StageWaits.outcomeOf]] reads, this decides. */
  private def typed(decision: ResolverDecision, stage: Set[Question]): services.identity.measures.TakeOutcome =
    decision.outcome match {
      case taken: services.identity.measures.TakeOutcome.Taken => if stage.isEmpty then taken else services.identity.measures.TakeOutcome.Pending(stage)
      case model                                  => if stage.isEmpty then model else services.identity.measures.TakeOutcome.Pending(decision.awaits ++ stage)
    }

  /** A cluster (or a take's correction) waiting on answers: its listings' digest and the questions it waits on — where
   *  only its fill's TMDB answers were missing (`blindAt`, the version it was read at), the TMDB questions the fill met
   *  unanswered, resolved again once something is filed or each is given up on, and until then read as the verdict that
   *  resolve gave (`read`). */
  private[agreement] final case class ClusterWait(listings: Long, gaps: Set[Question], blindAt: Option[Long] = None,
                                                 read: Option[StoredVerdict] = None)
}
