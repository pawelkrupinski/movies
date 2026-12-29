package services.identity.agreement

import models.ListingKey
import services.identity.measures.{Listing, Resolution, ResolverDecision}
import services.identity.vocabulary.{Question, VoterFamily}
import services.identity.NonFilmEvents

/**
 * What each model decision is TAKEN AS ([[decide]]): a model take read by its CORRECTION ([[AgreementCorrections]]), a
 * no-match by its families' VERDICT ([[ClusterVerdicts]]) and that verdict by its TAKE ([[AgreementTakes]]) — an event no
 * film database holds ([[NonFilmEvents]]) by none of them. Each stage is handed the evidence it reads
 * ([[AgreementEvidence]]) and what else it needs, never the pipeline; [[AgreementStage]] runs the pipeline over each
 * resolution, an apply at a time. Each verdict is decided under [[decidedUnder]]. Built by the stage's builders
 * ([[AgreementStageComposition]], the specs' `AgreementStageFixture`) and handed to the stage whole: the stage keeps
 * only what an apply does with it.
 */
private[agreement] final class AgreementPipeline(sources: AgreementSources.StageSources, identities: Seq[VoterFamily],
                                                 rules: services.identity.agreement.UnifiedRules, listedOn: Option[VoterFamily],
                                                 askNow: AgreementStage.AskNow,
                                                 private[agreement] val clock: java.time.Clock,
                                                 private[agreement] val tmdbReads: TmdbReadTracking) {

  /** What every stage of the pipeline reads, through the receipt being made ([[AgreementEvidence]]). */
  private[agreement] val evidence = new AgreementEvidence(sources, tmdbReads)

  /** What a stored verdict was decided under: the stage's code, the selected rules' version, and what the composition
   *  root configures it with outside that code ([[AgreementStage.configured]]) — a refit of the rules, or a family asked
   *  or let a film stand in one more country, decides every verdict again, as a change of the code does. The
   *  calibration is named by the evidence scored under it ([[AgreementEvidence.calibrationVersion]]). */
  private[agreement] val decidedUnder: String =
    s"${AgreementStage.RulesVersion}|${rules.version}|${AgreementStage.configured(sources.voters, identities, listedOn, evidence.calibrationVersion)}"


  /** The verdicts kept ([[VerdictIndex]]), by their cluster's key and by their listings' digest. */
  private[agreement] val verdicts = new VerdictIndex(sources)

  /** The stage's boot read of the stored verdicts ([[VerdictIndex.load]]): its builders call it once, before any apply --
   *  never the constructor (CLAUDE.md, "No IO at construction"). Returns the pipeline, loaded. */
  private[agreement] def loaded(): AgreementPipeline = { verdicts.load(); this }

  /** What the pipeline read of each model decision, kept while the model hands that same object over ([[DecisionCaches]]). */
  private[agreement] val caches = new DecisionCaches(evidence)
  import caches.{eventOf, reused}

  // THE PIPELINE ([[decide]]): a model take is read by its CORRECTION, a no-match by its families' VERDICT and that
  // verdict by its TAKE -- each stage handed the evidence it reads and the rest it needs, never the stage itself.
  /** The TMDB films a cluster's own evidence reaches, its posters' distances to them: what the takes and corrections read. */
  private[agreement] val candidates      = new AgreementCandidates(evidence, sources.changes)
  /** A cluster met in a new shape has its families asked inline ([[askNow]]). */
  private[agreement] val inline          = new InlineAsker(askNow, evidence.refetched)
  /** A model take read against the evidence that can contradict it. */
  private[agreement] val corrections = new AgreementCorrections(evidence, candidates, verdicts, inline, decidedUnder, listedOn)
  /** A no-match's take of its families' verdict: the agreed film, else the posters', the broadcast's, a fill's or the catalogue's. */
  private[agreement] val takes           = new AgreementTakes(evidence, candidates, rules, identities)
  /** A no-match's families' verdict, held while what it read stands. */
  private[agreement] val clusterVerdicts = new ClusterVerdicts(evidence, verdicts, takes, inline, decidedUnder)
  import corrections.{correctable, corrected}
  import AgreementTakes.taking
  import AgreementPipeline.Route

  /** What the model's `decision` is taken as: a model take read against the evidence that may correct it, a no-match
   *  the families, the posters, the screening days, a fill or the catalogue ids take a film for — else the decision as
   *  the model left it. What it reads and waits on is noted in `pass`. */
  def decide(decision: ResolverDecision, listingOf: ListingKey => Option[Listing], pass: AgreementPass): ResolverDecision =
    AgreementPipeline.routeOf(decision, corrections.correctability(decision), eventOf(decision, listingOf)) match {
      case Route.Correct =>
        val key = AgreementStage.correctionId(pass.keys.get(decision))
        pass.correcting += key
        reused(decision, corrected(decision, listingOf, key, pass))
      case Route.Keep => decision
      // an event no film database holds: no family is asked about it, no poster hashed, no verdict kept
      case Route.Event(why) => reused(decision, taking(decision)(ResolverDecision.Basis.Event, s"event, not a film: $why"))
      case Route.Unmatched  => reused(decision, unmatched(decision, listingOf, pass))
    }

  /** What a model no-match that bills a film is taken as: its cluster read, its families' verdict found or decided
   *  ([[ClusterVerdicts.verdictOf]]), and that verdict's take ([[AgreementTakes.verdictTake]]) — the decision as the model
   *  left it while there is none. What its take changes, a value, is applied once it is decided ([[AgreementTakes.applied]]). */
  private def unmatched(decision: ResolverDecision, listingOf: ListingKey => Option[Listing], pass: AgreementPass): ResolverDecision = {
    val cluster = caches.clusterOf(decision, pass.keys.get(decision), listingOf)
    import cluster.{id, listings, digest}
    pass.seen += id
    pass.shapes += digest
    val verdict = clusterVerdicts.verdictOf(decision, id, listings, digest, pass)
    takes.applied(id, takes.verdictTake(decision, cluster, caches.showing(decision, listings), verdict,
      verdict => caches.pieceOf(decision, verdict, listings)(takes.pieceOf)), pass)
  }

  /** The questions `listing`'s OWN facts lead the stage to ask -- its titles' and directors' searches and the records
   *  their hits name, as the stage asks them of any cluster holding it (the family verdicts over the listing alone, every
   *  gap they meet), and the posters the poster vote and veto read of it while they are not hashed: its venue poster
   *  ([[PosterEvidence.urls]]), then those of the films its own searches find ([[TakePosters.postersOf]] over the listing
   *  alone). None for an event no film database holds ([[NonFilmEvents]]), whose families are never asked nor its poster
   *  hashed -- a title shaped as a franchise's marathon reads as one here, the model's searches that may make it a film's
   *  ([[ResolverDecision.filmTitled]]) not read yet: its families are asked once its decision says so. What the model's
   *  input gate waits on before a listing's version is taken in (docs/design/identity-structural-fixes.md, fix 1: asking
   *  apart from deciding): a population-independent set, a
   *  function of the listing and the answers filed. Without the posters, a listing joined a cluster with one unhashed, the
   *  take waited on it, and the model's "no film" stood until the poster was filed seconds later (prod 11-07..11-10: UK
   *  "Hadoota" x14 and ES "DUNE" x6 on their own venue posters; US "Parkway Drive: Home" x83 and UK "Touché" x5 on a
   *  candidate film's). */
  def questionsOf(listing: Listing): Set[Question] =
    if NonFilmEvents.of(listing).isDefined then Set.empty
    else {
      candidates.questionsOf(listing)
    }

  /** Forget the listings read for each decision holding one of `keys`; whether one the pipeline reads — a cluster nothing
   *  took, a model take it corrects — holds any. */
  def forgetRead(resolution: Resolution, keys: Iterable[ListingKey]): Boolean = keys.nonEmpty && {
    val moved   = keys.toSet
    val touched = resolution.decisions.filter(_.members.exists(moved))
    caches.forgetRead(touched)
    touched.exists(decision => decision.film.isEmpty || correctable(decision))
  }

  /** Forget what the clusters `resolution` no longer holds were kept with — their verdicts, waits, candidates,
   *  corrections and the model's decisions — and store the verdicts `pass` moved. */
  def forgetGone(resolution: Resolution, pass: AgreementPass): Unit = {
    val stored = AgreementPipeline.storedOf(pass, verdicts.ids, decidedUnder)
    clusterVerdicts.forgetAllBut(pass.seen)
    inline.asked.filterInPlace(pass.shapes)
    candidates.forgetAllBut(pass.seen)   // a correction's candidates are read, never kept
    corrections.correctionWaits --= corrections.correctionWaits.keySet.toSet -- pass.correcting
    takes.forgetAllBut(pass.seen)
    stored.foreach((removed, moved) => verdicts.store(removed, moved))
    caches.retainOnly(resolution)
  }

  /** Does a verdict kept, or this apply's TMDB reads, read the TMDB record or search a filing under `id` comes as? */
  def reads(id: String): Boolean = verdicts.reads(id) || tmdbReads.reads(id)
  /** How many verdicts are kept. */
  def heldCount: Int = verdicts.size
  /** The verdicts kept, read afresh at each call. */
  def heldVerdicts(): Iterator[StoredVerdict] = verdicts.values

  /** What each cluster waits on, as the last apply left it ([[StageWaits]]): the waits the pipeline's stages keep, each
   *  cluster named by `keyOf`, and the takes standing meanwhile (`standingTakes`). */
  def waits(keyOf: ResolverDecision => String, standingTakes: StandingTakes, givenUp: Question => Boolean): StageWaits =
    new StageWaits(clusterVerdicts.waiting, takes.takeWaits, corrections.correctionWaits, keyOf, standingTakes, caches.digested,
      id => verdicts.get(id), id => verdicts.checkedAt(id, evidence.version), evidence, givenUp)

  /** How many clusters wait on a family's answer. */
  def waitingClusters: Int = clusterVerdicts.waiting.size

  /** Has a question been attempted ([[AgreementEvidence.tried]]), as its answers read now: one snapshot for every
   *  question the function returned is asked. */
  def tried: Question => Boolean = evidence.triedNow

  /** Is `year` another than the one the verdicts were read in? Then it is the year read from now, and every verdict that
   *  read another is read again ([[services.identity.vocabulary.Dependency.Year]]: an input no filing announces). */
  def yearTurned(year: Int): Boolean = year != evidence.yearNow && {
    evidence.yearNow = year
    verdicts.yearMoved(evidence): Unit // how many verdicts it unchecked is not asked
    true
  }

  /** The verdicts whose receipt read a question's attempt as it no longer reads, read again: how many. */
  def uncheckAttempted(): Int = verdicts.attemptsMoved(evidence)

  /** An apply at `version` begins: the kept verdicts' and candidates' passes begun, and — on the stage's `first` apply,
   *  which meets every cluster and asks none inline — every verdict stored under these rules, of the year it read,
   *  trusted to stand as of the boot: what this worker's families answered cannot have moved while it was down (prod PL
   *  2026-10-05: re-reading every verdict's answers at boot was a 40 s, 514 MB pass), and what was filed since is read
   *  again ([[VerdictIndex.trustStored]]) -- every search a stored receipt names among it, filed by this apply: the worker
   *  before may have filed one after its last apply. Every answer it reads is read through a snapshot of its own ([[AgreementEvidence.answers]]). */
  def opened(version: Long, apply: AgreementStage.Apply): Unit = {
    val first = apply == AgreementStage.Apply.First
    evidence.answersAfresh()
    verdicts.newPass(apply); candidates.newPass()
    inline.firstPass = first
    if first then verdicts.trustStored(decidedUnder, evidence)
    evidence.version = version
  }

  /** The apply ends: the families' verdicts it did not read again dropped, and the searches no receipt names and no take
   *  read any more (`unread`: the last apply's takes read them, this one's did not) dropped from the search index. */
  def closed(unread: Iterable[services.identity.vocabulary.CandidateQuery]): Unit = {
    evidence.applied()
    evidence.answersAfresh()   // the apply's answers dropped with it
    verdicts.searchesPruned(unread, reads)
  }

  /** Forget the listings read for every decision: each read again. */
  def forgetAllRead(): Unit = caches.forgetAllRead()
}

private[agreement] object AgreementPipeline {
  /** What the pipeline does with a model decision ([[routeOf]]). */
  enum Route {
    /** A model take read against the evidence that may correct it. */
    case Correct
    /** The decision stands as the model left it. */
    case Keep
    /** An event no film database holds, `why`. */
    case Event(why: String)
    /** A no-match its families, posters, screening days, a fill or the catalogue ids take a film for. */
    case Unmatched
  }

  /** How `decision` is read: a `correctable` take with no event cluster is corrected; one that is a take already, has
   *  unanswered questions, a fallback or no members stands; any other is an event (read from `event`, which only a
   *  decision that is neither of the above reads) or a no-match. */
  def routeOf(decision: ResolverDecision, correctable: AgreementCorrections.Correctable, event: => Option[String]): Route =
    if correctable == AgreementCorrections.Correctable.Yes then (if event.isEmpty then Route.Correct else Route.Keep)
    else if decision.film.isDefined || decision.unanswered > 0 || decision.fallback.isDefined || decision.members.isEmpty then Route.Keep
    else event.fold(Route.Unmatched)(Route.Event(_))

  /** What the apply `pass` stores of the verdicts: those `held` it no longer reads -- clusters and model takes it did not
   *  meet, and verdicts under other rules decided again to a wait, none under `decidedUnder` in their place (a cache of
   *  nothing now) -- removed, and the verdicts it moved but those kept; none where it stores nothing. */
  def storedOf(pass: AgreementPass, held: Set[String], decidedUnder: String): Option[(Set[String], Seq[StoredVerdict])] = {
    val renewed    = pass.moved.iterator.filter(_.rules == decidedUnder).map(_.id).toSet
    val superseded = pass.backfilled.toSet -- renewed
    val removed    = held -- pass.seen -- pass.correcting ++ superseded
    val moved      = pass.moved.filterNot(verdict => superseded(verdict.id)).toSeq
    Option.when(removed.nonEmpty || moved.nonEmpty)((removed, moved))
  }
}
