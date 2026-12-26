package services.identity.agreement

import scala.collection.concurrent.TrieMap

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, Dependency, Memo, Question, VoterFamily}

/**
 * The families' VERDICT on each cluster the model left unmatched ([[verdictOf]]): the one held ([[VerdictIndex]]) while
 * its listings and everything it read stand — its receipt, [[StoredVerdict.reads]] — else decided again over every
 * family's answers now ([[Agreement.weighed]], and the fill where none names a film: [[FillTake.filled]]), or,
 * while a family's answer is a gap, the questions the cluster waits on ([[waiting]]). A cluster met in a new shape has
 * its families asked `inline` first; one that has waited on questions all attempted SETTLES on the families that
 * answered ([[settles]], docs/design/identity-questions.md step 4). Each verdict is decided under `decidedUnder`: one
 * decided under other rules is decided again while the apply's backfill budget lasts.
 */
private[agreement] final class ClusterVerdicts(evidence: AgreementEvidence, verdicts: VerdictIndex, takes: AgreementTakes,
                                               inline: InlineAsker, decidedUnder: String) {
  /** The clusters a family has not answered for yet, at the `version` and listings' digest they were last resolved at,
   *  with the questions they wait on: not resolved again until one of those is answered or their listings move. */
  val waiting = TrieMap.empty[String, ClusterWait]

  /** Forget the waits of every cluster but those `seen`. */
  def forgetAllBut(seen: collection.Set[String]): Unit = waiting --= waiting.keySet.toSet -- seen

  /** The verdict held for the cluster `key` names with listings digesting to `digest` — under its key, else under
   *  whichever key it was filed by (a restart's keys lost or numbered otherwise, a pre-key verdict under its first
   *  listing): filed under `key` from now, the move stored with the apply's. A verdict stands on its listings and receipt,
   *  never on the key it was filed by. */
  private def heldFor(key: String, digest: Long, pass: AgreementPass): Option[StoredVerdict] =
    verdicts.heldFor(key, digest, pass.moved += _)

  /** A cluster the stage meets in this SHAPE (its listings digesting to `digest`) for the first time since it started —
   *  no verdict, wait or inline ask of that shape held, under ANY key: found by the digest, as a verdict is ([[heldFor]]),
   *  never by the key naming the cluster now — past its first pass, which meets every cluster:
   *  what [[askNow]] asks inline. A new key and a known key a scrape reshaped alike: under its kept key, PL "Bez końca" ×7
   *  (2026-10-23, 10-26) gained a listing whose title no family had been asked, waited on the queue, and was published
   *  lost until the answers came in half a minute later — where a cluster new to its key would have read them. */
  private[agreement] def newCluster(digest: Long): Boolean =
    inline.mayAsk(digest, verdicts.byListings(digest, VerdictIndex.Verdicts.Takes)) && !waiting.valuesIterator.exists(_.listings == digest)

  /** The cluster's verdict: the stored one while its listings and everything it read stand (its receipt,
   *  [[StoredVerdict.reads]]), else the resolver's over the answers now — `None` while a family's is a gap. Decided in
   *  rounds over what it reads ([[ClusterVerdicts.decided]], [[VerdictKey]]): each read once, and what the decision
   *  changes — the waits, the index's checks, the budgets, what the apply asks — applied once it is decided. */
  private[agreement] def verdictOf(decision: ResolverDecision, id: String, listings: Seq[Listing], digest: Long,
                        pass: AgreementPass): Option[StoredVerdict] = {
    // a wait is decided for one shape of the cluster: one kept for another is no wait of this one, whatever decides it now
    if (waiting.get(id).exists(_.listings != digest)) waiting -= id
    val found   = heldFor(id, digest, pass)
    val source  = new VerdictSource(evidence, verdicts, inline, this, id, listings, digest, found, pass)
    val cluster = ClusterVerdicts.Cluster(id, listings, digest, found, waiting.get(id), decidedUnder, pass.version, evidence.version,
      evidence.yearNow, pass.validatesNext, pass.backfillLeft)
    val tmdb     = evidence.tmdb
    val weighing = ClusterVerdicts.Weighing(evidence.families, VerdictSource.voted(_, decision, tmdb),
      takes.filled(decision))
    applied(id, digest, HeldAnswers.rounds(source.read)(ClusterVerdicts.decided(_, cluster, weighing))._1, pass)
  }

  /** `outcome`'s changes made, in the apply `pass` and the stage's waits and index; its verdict. */
  private def applied(id: String, digest: Long, outcome: ClusterVerdicts.Outcome, pass: AgreementPass): Option[StoredVerdict] = {
    val changes = outcome.changes
    pass.asked ++= changes.asked
    pass.validated += changes.validated
    if (changes.cleanMet) pass.cleanMet()
    if (changes.backfill && pass.backfill()) pass.backfilled += id
    pass.resolves += changes.resolves
    changes.waiting.foreach(_.fold(waiting -= id)(waiting(id) = _))
    indexed(id, digest, changes.index, pass)
    outcome.verdict
  }

  /** The index's change `change` of cluster `id`'s verdict made: a verdict decided stored (moved, when it is not the one
   *  held) and checked at the apply's version. */
  private def indexed(id: String, digest: Long, change: Option[ClusterVerdicts.IndexChange], pass: AgreementPass): Unit = change.foreach {
    case ClusterVerdicts.IndexChange.Checked         => verdicts.check(id, digest, pass.version)
    case ClusterVerdicts.IndexChange.Unchecked       => verdicts.uncheck(id)
    case ClusterVerdicts.IndexChange.Decided(verdict) =>
      if (!verdicts.get(id).contains(verdict)) pass.moved += verdict
      verdicts.check(id, digest, pass.version)
  }

  /** The questions a settled verdict's families never answered ([[settles]]): its receipt's unanswered entries
   *  ([[Dependency.Unanswered]]) — read off the verdict found by its listings, never kept by a key, so a restart's
   *  keys lost or renumbered ask each cluster's own. */
  private[agreement] def unreached(verdict: StoredVerdict): Iterator[Question] =
    verdict.unanswered.iterator.flatMap(evidence.staleOf)
}

private[agreement] object ClusterVerdicts {
  import ResolveKeys.AllAnswered

  /** What a cluster's verdict is decided over besides the answers it reads: the cluster `id` (its `listings`, digesting
   *  to `digest`), the verdict `found` for it and the wait `kept` for it, the rules verdicts are decided under now, the
   *  apply's `version` and the answers' (`answersVersion`), the year it reads a release as current by, whether the next
   *  clean verdict is the full validation's to read again ([[AgreementPass.validatesNext]]) and whether the backfill
   *  budget has one left ([[AgreementPass.backfillLeft]]). */
  final case class Cluster(id: String, listings: Seq[Listing], digest: Long, found: Option[StoredVerdict], kept: Option[ClusterWait],
                           decidedUnder: String, version: Long, answersVersion: Long, thisYear: Int, validates: Boolean,
                           backfillLeft: Boolean)

  /** How a cluster's verdict weighs the families' verdicts besides the answers it reads: the `families` in their order,
   *  TMDB's `vote` on the model's decision ([[VerdictSource.voted]]) and the `fill` ([[FillTake.filled]]), each read over
   *  what the verdict holds. */
  final case class Weighing(families: Seq[VoterFamily], vote: HeldAnswers => Noted[Option[SourceRecord]], fill: FillTake.Decide)

  /** What a decision does to the stage's index of verdicts. */
  enum IndexChange {
    /** The verdict kept checked at the apply's version. */
    case Checked
    /** The verdict kept checked no more: read again at its next decision. */
    case Unchecked
    /** `verdict` decided: stored, and checked at the apply's version. */
    case Decided(verdict: StoredVerdict)
  }

  /** What a cluster's verdict changes once decided: the questions the apply asks, what the full validation read, whether
   *  a clean verdict was met ([[AgreementPass.cleanMet]]), whether it spends the backfill budget and how many resolves it
   *  cost, its wait (`Some(None)`: none kept) and the index's change. */
  final case class Changes(asked: Set[Question] = Set.empty, validated: Memo.Validation = Memo.Validation.None,
                           cleanMet: Boolean, backfill: Boolean, resolves: Int = 0,
                           waiting: Option[Option[ClusterWait]] = None, index: Option[IndexChange] = None) {
    def asking(more: Set[Question]): Changes = copy(asked = asked ++ more)
  }

  /** The verdict decided, and what deciding it changes. */
  final case class Outcome(verdict: Option[StoredVerdict], changes: Changes)

  /** The cluster's verdict over the answers `held` ([[ClusterVerdicts.verdictOf]]): the one found while it stands, else
   *  the wait while it is not due, else the resolver's over the families' answers now. A function of what it reads: read
   *  in rounds ([[HeldAnswers.decided]]), it changes nothing itself. */
  def decided(held: HeldAnswers, cluster: Cluster, weighing: Weighing): Outcome = {
    import cluster.{found, decidedUnder}
    // settled without some families: their questions asked on every pass — one answered reads the verdict again
    val unreached = if (found.isDefined) held(ReceiptKeys.Unreached) else Set.empty[Question]
    val kept      = found.filter(_.rules == decidedUnder).map(_ => stands(held, cluster))
    kept.filter(_._1).map { case (_, changes) => Outcome(found, changes.asking(unreached)) }
      // decided under other rules (a deploy's, or before receipts were whole): decided again while the apply's backfill
      // budget lasts, standing as it was until a later apply's reaches it — a deploy's boot resolves no whole corpus. One
      // under these rules whose answers moved spends none of it: decided again now, never standing on a stale receipt.
      // One decided again to a wait is dropped with the apply ([[AgreementPipeline.forgetGone]]): it neither stands
      // again nor spends a later apply's budget again while its cluster waits
      .getOrElse {
        val other   = found.filter(_.rules != decidedUnder)
        val changes = kept.fold(Changes(cleanMet = false, backfill = false))(_._2).asking(unreached).copy(backfill = other.isDefined)
        if (other.isDefined && !cluster.backfillLeft) Outcome(other, changes)
        else waitedOrResolved(held, cluster, weighing, changes)
      }
  }

  /** The verdict while the cluster waits on questions not all answered yet — a resolve now could reach no verdict — or,
   *  its fill read blind, the verdict that read gave, at answers nothing has been filed over since: a resolve now would
   *  read the very same. Else the families' verdict now ([[resolved]]). */
  private def waitedOrResolved(held: HeldAnswers, cluster: Cluster, weighing: Weighing, changes: Changes): Outcome =
    cluster.kept.filter(w => w.listings == cluster.digest && !due(held, w, cluster.answersVersion)) match {
      case Some(w) => Outcome(w.read, changes.asking(w.gaps))
      case None    => resolved(held, cluster, weighing, changes)
    }

  /** Does the kept verdict stand at the apply's version? While none of its reads was filed since it was checked
   *  ([[Memo.clean]]), else while each reads as it did: a stale answer among its reads, read again, asked again — and, at
   *  the full validation's turn, read again whole though the index calls it standing, a drift decided again. */
  private def stands(held: HeldAnswers, cluster: Cluster): (Boolean, Changes) = {
    // a filing of what it read is compared by value, that answer alone read again: one that moved nothing leaves it
    // standing — when every TMDB search was filed under one id, any search filed anywhere read every verdict that read
    // one whole (DE 2026-10-27: ~4 s, 1.5 GB an apply); each search has its own since (docs/design/search-filing-ids.md)
    val cleaned = held(ReceiptKeys.Clean)
    // read again because an answer was filed: a stale one among its reads is asked again too — a quiet tick reads none
    val stale   = if (cleaned.clean && cleaned.reread) held(ReceiptKeys.Stale) else Set.empty[Question]
    if (cleaned.clean && cluster.validates) {
      // the full validation's: read again whole, though the index calls it standing — a drift is decided again
      val checked = held(ReceiptKeys.Verified)
      (checked.drifted == 0, Changes(stale, checked, cleanMet = true, backfill = false))
    }
    else if (cleaned.clean) (true, Changes(stale, cleanMet = true, backfill = false))
    else if (held(ReceiptKeys.Stands)) (true, Changes(held(ReceiptKeys.Stale), cleanMet = false, backfill = false, index = Some(IndexChange.Checked)))
    else (false, Changes(cleanMet = false, backfill = false))
  }

  /** The cluster's verdict, the resolver asked again over every family's answers now — `None`, and the cluster kept
   *  waiting on its questions, while one is a gap. A cluster met in a new shape has its families asked inline first, in
   *  its own rounds ([[InlineAsker.decided]]), and is weighed over the answers as they stand after. Settled once every
   *  question it waits on was attempted: the question memory's to say, never the cluster's past. */
  private def resolved(held: HeldAnswers, cluster: Cluster, weighing: Weighing, before: Changes): Outcome = {
    val first         = familiesOf(held, weighing.families)
    val (read, after) =
      if (first.value.contains(Answer.Unknown) && held(ResolveKeys.NewShape))
        InlineAsker.decided(held, InlineAsker.Rounds(first, first.asked))(familiesOf(_, weighing.families), (_, now, asked) => stillAsking(now, asked))
      else (first, held)
    val changes  = before.asking(read.asked).copy(resolves = 1)
    val unknown  = read.value.contains(Answer.Unknown)
    if (unknown && !after(HeldAnswers.AllTried(read.asked))) Outcome(None, changes.copy(waiting = Some(Some(ClusterWait(cluster.digest, read.asked)))))
    else weighed(after, cluster, weighing, read, changes)
  }

  /** What an inline ask's next round asks after reading `now`, given everything `asked` so far: the gaps left, while a
   *  family's verdict is one. */
  private def stillAsking(now: Noted[Seq[Answer[FamilyVerdict]]], asked: Set[Question]): Set[Question] =
    if (now.value.contains(Answer.Unknown)) now.asked -- asked else Set.empty

  /** Every family's verdict on the cluster, in the families' order, read in one round ([[ResolveKeys.Verdict]]): their
   *  values, and the gaps they met and what they read together. */
  private def familiesOf(held: HeldAnswers, families: Seq[VoterFamily]): Noted[Seq[Answer[FamilyVerdict]]] = {
    val keys = families.map(ResolveKeys.Verdict(_))
    held.hold(keys)
    Noted.all(keys.map(held(_)))
  }

  /** The verdict the families' answers (`families`) come to — their agreement weighed, and the fill where none names a
   *  film — with its receipt: kept and checked at the apply's version, or, its fill having met TMDB questions not
   *  answered yet, held as the cluster's wait on them and kept by none — until each is given up on: then kept with no
   *  fill, the keep-previous-or-none R1 allows, never a fill decided without them. */
  private def weighed(held: HeldAnswers, cluster: Cluster, weighing: Weighing, families: Noted[Seq[Answer[FamilyVerdict]]],
                      before: Changes): Outcome = {
    val year    = held(ResolveKeys.Year)
    val known   = families.value.flatMap(_.answered)
    val stated  = VerdictSource.statedIn(held, cluster.listings)
    // the vote's record is TMDB's: the venues' lookups answer venue pages alone, every film unknown (the worker's
    // VenuePageLookups), so read there the vote linked to no family's pick by its facts in production, while a
    // whole resolve handed one lookups for both linked it -- 26 takes prod kept as none on 2026-10-27 (DE
    // "Rental Family" ×9, "Dolly" ×9, PL "Ice Cream Man" ×4, …): each verdict read its vote's record as unknown
    val vote    = weighing.vote(held)
    val weighed = Agreement.weighed(cluster.listings, known, vote.value, Some(cluster.thisYear), stated)
    // an agreement only review sites make is taken as nothing ([[taken]]): the fill reads the cluster as one none agreed on
    val fill    = if (weighed.agreed.exists(_.families.exists(_.namesFilms))) Noted[Answer[Option[StoredFill]]](Answer.Known(None))
      else weighing.fill(held, FillTake.Unfilled(cluster.listings, known, stated, cluster.thisYear, weighing.families))
    // settled: what none answered is in the receipt as unanswered ([[Recording]]), so its answer, once filed, reads
    // the verdict again
    val reads   = families.reads ++ year.map(Dependency.Year -> _) ++ vote.reads ++ fill.reads
    val verdict = StoredVerdict(cluster.id, cluster.digest, reads, weighed.agreed, cluster.decidedUnder, fill.value.answered.flatten,
      refused = weighed.refused)
    val changes = before.asking(fill.asked)
    // the fill met TMDB questions not answered yet: this pass reads the verdict, none keeps it — kept, it stood once
    // TMDB had answered (its reads are the families' only), and the fill was never read again (PL "Lalka (Dolly)" ×5).
    // The wait holds what the pass read, handed back while nothing is filed: dropped, the next decision of the same
    // cluster at the same answers read no verdict and took none — a re-resolve of the family elsewhere flipped the
    // take, the next filing flipped it back (UK Cineworld's "RBO Cinema Season 2026-27: La Fanciulla Del West" ×73).
    // It names those questions, so the one retry and give-up path ends it (R1: every wait ends); one given up on whole
    // keeps the verdict with no fill, its receipt holding the searches unanswered: their filing reads it again
    if (fill.value == Answer.Unknown && !held(ResolveKeys.AllGivenUp(fill.asked))) Outcome(Some(verdict), changes.copy(index = Some(IndexChange.Unchecked),
      waiting = Some(Some(ClusterWait(cluster.digest, fill.asked, blindAt = Some(cluster.version), read = Some(verdict))))))
    else Outcome(Some(verdict), changes.copy(index = Some(IndexChange.Decided(verdict)), waiting = Some(None)))
  }

  /** Is a waiting cluster due a resolve? Once every question it waits on is answered — any gap left, and the families
   *  could reach no verdict, so resolving on each answer as a backlog drains (every cluster gets one, every tick) only
   *  re-ran the same partial resolve: prod PL 2026-10-04, 25–48 s an agreement phase after the per-question fix — or once
   *  it settles ([[settles]]): then it is decided on the families that answered. A fill read blind waits on TMDB's
   *  answers to the questions it names: due once something is filed (the answers at another `version`), not every
   *  pass, or once each was tried: read again, its read asks live what each one's retry backoff lets, until TMDB answers
   *  or the question memory gives it up -- the stage's own resolve is the only asker of these questions, so a wait due
   *  only on a filing was retried by none, and ended only when something unrelated was filed (R1: every wait ends). */
  private def due(held: HeldAnswers, waiting: ClusterWait, version: Long): Boolean =
    waiting.blindAt.fold(held(AllAnswered(waiting.gaps)))(_ != version) || settles(held, waiting)

  /** The one settle rule (docs/design/identity-questions.md, step 4): a cluster every one of whose questions has been
   *  attempted ([[AgreementEvidence.tried]]) is decided on the families that answered, the rest left out as no verdict —
   *  no clock, and a question merely handed to `ask` holds it. A fill read blind is decided again then, and waits on
   *  until its questions are given up on ([[weighed]]): no fill is decided without them. Settling ends the wait, not the
   *  asking: its unanswered questions stay in [[ClusterVerdicts.unreached]], asked on every pass, and the first of them
   *  answered reads the cluster again ([[ClusterVerdicts.verdictOf]]). */
  private def settles(held: HeldAnswers, waiting: ClusterWait): Boolean = held(HeldAnswers.AllTried(waiting.gaps))
}
