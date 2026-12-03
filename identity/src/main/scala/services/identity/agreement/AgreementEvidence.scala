package services.identity.agreement

import scala.collection.mutable

import models.ListingKey
import services.identity.measures.Film
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, DetailFacts, Hit, Question, VoterFamily}
import services.identity.{IdentityCalibration, IdentityLookups, ReadEvent}
import services.titles.TitleNormalizer

/**
 * The EVIDENCE the agreement stage decides on, and how it is read: the families' answers, the venues' pages and TMDB's
 * lookups — each read noted in the RECEIPT of the decision being made as it reads them in rounds ([[HeldLookups]], this
 * the [[KeySource]] of what every decision shares), and read again ([[reread]], [[digestNow]]) when a filing reaches a
 * receipt that names it: as the apply's [[answers]] hold it, the one version every reader of the apply reads
 * ([[AgreementSnapshot]]). An answer attempted and not given
 * is read by the settle rule here too ([[tried]], [[settled]]).
 *
 * The stage hands it to each of its parts — the candidates, the takes, the corrections — as the one way they read: none
 * of them reaches the stage itself. `version` and `yearNow` are the apply under way's, set by the stage as it starts one.
 */
private[agreement] final class AgreementEvidence(sources: AgreementSources.EvidenceSource, val tmdbReads: TmdbReadTracking) extends KeySource {
  val calibration: IdentityCalibration          = sources.calibration
  /** The calibration the evidence is scored under, as a verdict's rules name it ([[AgreementStage.configured]]). */
  private[agreement] def calibrationVersion: String = calibration.##.toString
  val attempted: Question => Boolean            = sources.attempted
  val normalizer: TitleNormalizer               = sources.normalizer

  /** The evidence nodes the model's resolver reads of `listings` through `lookups` ([[IdentityResolver.evidenceOf]]):
   *  their TMDB candidates, each scored, under the stage's normalizer and calibration. */
  def nodesOf(listings: Seq[Listing], lookups: IdentityLookups): Seq[services.identity.IdentityResolver.NodeEvidence] =
    services.identity.IdentityResolver.evidenceOf(listings, lookups, normalizer, calibration)(_ => true)

  /** The evidence nodes ([[nodesOf]]) read through `lookups` — none while an answer they read is a gap. */
  def knownNodesOf(listings: Seq[Listing], lookups: IdentityLookups): Option[Seq[services.identity.IdentityResolver.NodeEvidence]] = {
    val noting = new AgreementEvidence.UnknownNoting(lookups)
    val nodes  = nodesOf(listings, noting)
    Option.unless(noting.unknown)(nodes)
  }

  /** Each family's calibration: TMDB's, its search priors' spread scaled by the family's [[VoterFamily.priorSpread]]. */
  val calibrations: Map[VoterFamily, IdentityCalibration] = sources.voters.map(family => family -> calibration.withPriorSpread(family.priorSpread)).toMap

  /** A new snapshot of the families', posters', catalogue's and finds' answers ([[AgreementSnapshot]]): what one unit of
   *  work reads them through -- an apply, one listing's questions, one look at the waits. */
  def snapshot(): AgreementSnapshot = AgreementSnapshot.of(sources, sources.tmdbOf, sources.tmdbLookups)

  /** The venues' lookups: their pages, and nothing of TMDB's, whatever `venuePages` answers besides ([[AgreementEvidence.PagesOnly]]) —
   *  what the worker hands the stage there (VenueDetailLookups), so a harness handing one lookups for both roles reads
   *  as production reads. Handed TMDB's records through this role, every harness read the model's vote by its facts
   *  where production read it unknown, and none of them saw prod keep 26 takes a whole resolve made (2026-10-27). */
  val venues: IdentityLookups = AgreementEvidence.PagesOnly(sources.venuePages)

  /** `listing`'s venue detail page as a cluster's digest reads it ([[AgreementPipeline]]): none without one. */
  def detailMark(listing: Listing): String = if (venues.hasDetail(listing)) "\u0001" + venues.detail(listing) else ""
  /** The listing with the year, directors, running time, original title and countries its venue's own page states where
   *  the listing does not ([[services.identity.Evidence.of]], as the model reads it): what the agreement's listing votes
   *  and title check read, never what rules a film out ([[Agreement.agreed]]). PL "The Taxidermist | Splat!FilmFest" bills no director; its page credits Paulo Nascimento.
   *  Marked as holding its page's facts (`pageFacts`), which are a catalogue's claim where the page is a listings site's
   *  catalogue entry ([[services.identity.SourceReliability.listingsSiteEntry]]: Flicks). */
  def asStated(listing: Listing): Listing = AgreementEvidence.statedBy(listing, venues.hasDetail(listing), venues.detail(listing))

  /** Is there a TMDB to read at all? A harness without one reads no poster and no candidate. */
  def hasTmdb: Boolean = sources.tmdbLookups.isDefined

  /** TMDB's lookups as the apply under way reads them, its [[answers]]' ([[lookedIn]]). */
  def looked: Option[IdentityLookups] = lookedIn(answers)
  /** TMDB's lookups as `answers` hold them, each read tracked among the apply's ([[Tracked]]): one for each snapshot. */
  def lookedIn(answers: AgreementSnapshot): Option[IdentityLookups] =
    answers.held(AgreementEvidence.Looked)(answers.tmdb.map(new Tracked(_)))

  /** The version of the families' answers the apply under way runs at, and the year it reads a release as current by
   *  — an input every verdict's receipt names ([[Dependency.Year]]): set by the stage as it starts an apply. */
  var version = -1L
  var yearNow = -1
  /** The answers the apply under way reads, one version of each ([[AgreementSnapshot]]): set by the stage as it starts
   *  an apply, with `version`. What a unit of work besides an apply reads ([[AgreementPipeline.questionsOf]], a look at
   *  the waits) is a [[snapshot]] of its own. */
  private val applying = new java.util.concurrent.atomic.AtomicReference[AgreementSnapshot](snapshot())
  def answers: AgreementSnapshot = applying.get
  /** The apply under way reads `now` ([[answers]], [[looked]]). */
  def answering(now: AgreementSnapshot): Unit = applying.set(now)
  /** An apply begins, or ends: what it reads from now is a [[snapshot]] of its own. */
  def answersAfresh(): Unit = answering(snapshot())
  /** The apply's answers, by role. */
  def posters: services.identity.vocabulary.PosterAnswers = answers.posters
  def tmdbOf: String => Answer[Option[Int]]              = answers.tmdbOf
  /** `questions` were just asked inline: the apply reads them again ([[AgreementSnapshot.refetched]]). */
  def refetched(questions: Set[Question]): Unit = answers.refetched(questions)

  /** [[tried]], as one look's own snapshot reads the answers: for a unit of work besides the apply (the waits, the hand-over). */
  def triedNow: Question => Boolean = { val now = snapshot(); tried(_, now) }

  /** The questions `listing`'s own facts lead the stage to ask ([[AgreementPipeline.questionsOf]]): its families' verdicts
   *  over it alone, then the posters `posters` reads (its venue poster, the films its searches find) -- one unit of work,
   *  read through a snapshot of its own, never the apply's under way. */
  def questionsOf(listing: Listing, posters: (Listing, mutable.Set[Question], AgreementSnapshot, Option[IdentityLookups]) => Unit): Set[Question] = {
    val gaps    = mutable.Set.empty[Question]
    val alone   = snapshot()
    verdictsOf(Seq(listing), gaps, mutable.Map.empty, alone)
    posters(listing, gaps, alone, lookedIn(alone))
    gaps.toSet
  }

  /** `reads`, a KEPT read's receipt, read again on the way to the decision being made: its TMDB records and searches
   *  among what the apply read ([[TmdbReadTracking]]), as a fresh read's rounds track them ([[HeldLookups.fetched]]). */
  def tracked(reads: collection.Map[Dependency, Long]): Unit =
    reads.keysIterator.foreach {
      case Dependency.Lookup(_, _, Question.FilmRecord(film)) => tmdbReads.record(film)
      case Dependency.Lookup(_, _, Question.Candidate(query)) => tmdbReads.queried(query)
      case _                                                  => ()
    }

  /** `inner`, each read of TMDB's records and searches tracked among what the apply read ([[TmdbReadTracking]]). */
  private final class Tracked(inner: IdentityLookups) extends services.identity.ForwardingIdentityLookups(inner) {
    private def record[A](tmdbId: Int, answer: Answer[A]): Answer[A] = { tmdbReads.record(tmdbId); answer }
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]]          = { tmdbReads.queried(query); inner.candidates(query) }
    override def film(tmdbId: Int): Answer[Option[Film]]                      = record(tmdbId, inner.film(tmdbId))
    override def releaseDay(tmdbId: Int): Answer[Option[java.time.LocalDate]] = record(tmdbId, inner.releaseDay(tmdbId))
    override def cast(tmdbId: Int): Answer[Option[Seq[String]]]               = record(tmdbId, inner.cast(tmdbId))
    override def overview(tmdbId: Int): Answer[Option[services.identity.vocabulary.ProseWords]] = record(tmdbId, inner.overview(tmdbId))
  }

  /** The digest of what `read` reads now ([[reread]]), of the listings `listingOf` names: the one digest a receipt
   *  records it by ([[Dependency.digest]]), so no kind is compared in another form than it was recorded in. */
  def digestNow(read: Dependency, listingOf: ListingKey => Option[Listing], answers: AgreementSnapshot): Option[Long] =
    reread(read, listingOf, answers).map(Dependency.digest)
  /** What `read` — one no listing names: the year, an attempt — digests to now. A receipt records it by this, the reader it
   *  is compared through ([[digestNow]]): one form both ways. */
  def readNow(read: Dependency, answers: AgreementSnapshot): Option[Long] = digestNow(read, _ => None, answers)
  /** [[digestNow]] and [[readNow]] over the apply's [[answers]]. */
  def digestNow(read: Dependency, listingOf: ListingKey => Option[Listing]): Option[Long] = digestNow(read, listingOf, answers)
  def readNow(read: Dependency): Option[Long] = readNow(read, answers)

  /** What a receipt's dependency reads now — the one reader a receipt is compared through: a family's answer, as
   *  [[AgreementEvidence.recording]] notes it, as `answers` hold it (the unit of work's one version); TMDB's and the venues' lookups', as [[HeldLookups]] notes them, a detail page of
   *  a listing `listingOf` names; whether a question was attempted; the year the apply reads by. None for one nothing
   *  reads again — what holds it never stands. */
  def reread(read: Dependency, listingOf: ListingKey => Option[Listing], answers: AgreementSnapshot): Option[Answer[?]] = read match {
    case Dependency.Attempted(question)     => Some(Dependency.attemptRead(attempted(question)))
    case Dependency.Year                    => Some(Dependency.yearRead(yearNow))
    case Dependency.Lookup(Dependency.Via.Venues, aspect, question) => AgreementEvidence.reread(venues, aspect, question, listingOf)
    case Dependency.Lookup(Dependency.Via.Tmdb, aspect, question)   => answers.tmdb.flatMap(AgreementEvidence.reread(_, aspect, question, listingOf))
    case Dependency.Answer(Question.Family(family, question)) => answers.answerOf(family, question)
    case Dependency.Asked(_) | Dependency.Unparsed(_) => None
  }

  /** Has the family answered `question` since — any answer, fresh? Read per waiting cluster, per tick: an answer filed
   *  for another cluster's question resolves none of the rest again (prod PL 2026-10-04: re-resolving every waiting
   *  cluster on each filing ran a 24 s, 540 MB agreement phase back to back). */
  def answered(gap: Question, answers: AgreementSnapshot): Boolean = gap match {
    case Question.Family(family, question) => answers.freshOf(family, question).contains(true)
    case _                                 => false
  }
  /** As the apply's [[answers]] hold it. */
  def answered(gap: Question): Boolean = answered(gap, answers)

  /** Has `gap` been attempted: an answer to it held — a stale one too, read all the same — or, by `attempted`, asked and
   *  come to a durable non-answer or a failure? */
  def tried(gap: Question, answers: AgreementSnapshot): Boolean = gap match {
    case family: Question.Family => answered(gap, answers) || reread(Dependency.Answer(family), _ => None, answers).exists(_ != Answer.Unknown) || attempted(gap)
    case _                                 => attempted(gap)
  }
  /** As the apply's [[answers]] hold it. */
  def tried(gap: Question): Boolean = tried(gap, answers)

  def wasAttempted(question: Question): Boolean = attempted(question)
  def wasTried(question: Question): Boolean     = tried(question)
  /** The keys every decision shares as `now` holds them -- a unit of work's own snapshot ([[snapshot]]) -- rather than the
   *  apply's: what that unit's decisions read their keys of. */
  def over(now: AgreementSnapshot): KeySource = new AgreementEvidence.SnapshotKeys(this, now)

  /** [[Agreement.settledBy]] this stage's `attempted`. */
  def settled[A](question: Question, answer: Answer[A]): Answer[A] = Agreement.settledBy(attempted)(question, answer)

  /** A family's answer a receipt holds that is stale, as the question to ask again. */
  def staleOf(read: Dependency, answers: AgreementSnapshot): Option[Question] = read match {
    case Dependency.Answer(question @ Question.Family(family, asked)) if answers.freshOf(family, asked).contains(false) => Some(question)
    case _                                                                                                           => None
  }
  /** As the apply's [[answers]] hold it. */
  def staleOf(read: Dependency): Option[Question] = staleOf(read, answers)

  /** The families' verdicts the last applies resolved, each handed back while all it read reads alike ([[FamilyVerdicts]]). */
  val familyVerdicts = FamilyVerdicts.over(venues, normalizer, calibrations)
  /** The apply ends: the families' verdicts it did not read again dropped ([[FamilyVerdicts.applied]]). */
  def applied(): Unit = familyVerdicts.applied()

  /** The families, in their order: the order their verdicts and searches are read in. */
  def families: Seq[VoterFamily] = answers.familiesInOrder.map(_._1)

  /** `family`'s verdict on `listings`, as the apply's answers hold them ([[FamilyVerdicts.verdict]]) -- each question read
   *  noted in `reads`, each gap in `gaps`. */
  def familyVerdict(listings: Seq[Listing], family: VoterFamily, gaps: mutable.Set[Question], reads: mutable.Map[Dependency, Long]): Answer[FamilyVerdict] =
    familyVerdicts.verdict(listings, answers.families(family), gaps, reads)

  /** `family`'s verdict on `listings` ([[familyVerdict]]), with the gaps it met and what it read: what a decision's
   *  source reads of a family's verdict key ([[ResolveKeys.Verdict]], [[CorrectionKeySource.Verdict]]). */
  def notedVerdict(listings: Seq[Listing], family: VoterFamily): Noted[Answer[FamilyVerdict]] = {
    val gaps  = mutable.Set.empty[Question]
    val reads = mutable.Map.empty[Dependency, Long]
    val verdict = familyVerdict(listings, family, gaps, reads)
    Noted(verdict, gaps.toSet, reads.toMap)
  }

  /** Every family's verdict on `listings`, in the families' order — each question read noted in `reads`, each gap in
   *  `gaps`. */
  def verdictsOf(listings: Seq[Listing], gaps: mutable.Set[Question], reads: mutable.Map[Dependency, Long]): Seq[Answer[FamilyVerdict]] =
    verdictsOf(listings, gaps, reads, answers)
  def verdictsOf(listings: Seq[Listing], gaps: mutable.Set[Question], reads: mutable.Map[Dependency, Long],
                 answers: AgreementSnapshot): Seq[Answer[FamilyVerdict]] =
    familyVerdicts.verdicts(listings, answers.familiesInOrder, gaps, reads)

  /** The TMDB film a record names: its TMDB id, else the film TMDB finds by its IMDb id — `Unknown` while that find is
   *  not answered yet, the IMDb id then noted in `finding`; `Failed` once it was attempted and not answered
   *  ([[Agreement.tmdbFound]]), which a reader decides on as naming none ([[Answer.failedAs]]). */
  def tmdbFilmOf(tmdbId: Option[Int], imdb: Option[String], finding: mutable.Set[Question]): Answer[Option[Int]] =
    AgreementEvidence.filmNamed(tmdbId, imdb, finding, attempted)(id => { tmdbReads.find(id); answers.tmdbOf(id) })
}

private[agreement] object AgreementEvidence {
  /** `evidence`'s keys as `now` holds them ([[over]]). */
  private final class SnapshotKeys(evidence: AgreementEvidence, now: AgreementSnapshot) extends KeySource {
    def answers: AgreementSnapshot                = now
    def venues: IdentityLookups                   = evidence.venues
    def tmdbReads: TmdbReadTracking               = evidence.tmdbReads
    def wasAttempted(question: Question): Boolean = evidence.attempted(question)
    def wasTried(question: Question): Boolean     = evidence.tried(question, now)
  }

  /** The TMDB film a record names: its TMDB id, else the film TMDB finds by its IMDb id (`found`) -- `Unknown` while that
   *  find is not answered yet, the IMDb id then noted in `finding`; `Failed` once it was `attempted` and not answered
   *  ([[Agreement.tmdbFound]]). */
  def filmNamed(tmdbId: Option[Int], imdb: Option[String], finding: mutable.Set[Question], attempted: Question => Boolean)(
      found: String => Answer[Option[Int]]): Answer[Option[Int]] =
    tmdbId.fold(imdb.fold[Answer[Option[Int]]](Answer.Known(None))(Agreement.tmdbFound(found, _, finding, attempted)))(film => Answer.Known(Some(film)))

  /** Where a snapshot holds TMDB's lookups as the stage tracks them ([[lookedIn]]). */
  private case object Looked

  /** A model decision's cluster as its evidence is read: its key, its listings sorted, and their digest with TMDB's vote
   *  on it — what its verdict and take are read and kept by. */
  final case class Cluster(id: String, listings: Seq[Listing], digest: Long)
  /** A decision's listings (its `members`), sorted by key. */
  def sortedListings(members: Seq[ListingKey], listingOf: ListingKey => Option[Listing]): Seq[Listing] =
    members.flatMap(listingOf).sortBy(_.key)(using ListingKey.ordering)
  /** One of `listings`, by its key: a receipt reads the detail page of its cluster's own listings alone. */
  def listingIn(listings: Seq[Listing]): ListingKey => Option[Listing] = key => listings.find(_.key == key)

  /** `listing` with what its venue's detail `page` states, where it has one (`hasPage`) and it is known ([[asStated]]). */
  def statedBy(listing: Listing, hasPage: Boolean, page: => Answer[Option[DetailFacts]]): Listing =
    if (!hasPage) listing else page.answered.flatten.fold(listing)(listing.withPage)

  /** `inner`'s venue pages alone: TMDB's searches and records unknown, a film's cast and description none to go on —
   *  as the worker's venue lookups answer them (VenueDetailLookups). TMDB is the stage's `tmdb`. */
  final class PagesOnly private (val inner: IdentityLookups) extends IdentityLookups {
    def hasDetail(listing: Listing): Boolean                       = inner.hasDetail(listing)
    def detail(listing: Listing): Answer[Option[DetailFacts]]      = inner.detail(listing)
    override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[Int], details: Iterable[Listing]): Unit =
      inner.prefetch(Nil, Nil, details)
    override def prefetchAnswered(): Unit                          = inner.prefetchAnswered()
    def candidates(query: CandidateQuery): Answer[Seq[Hit]]        = Answer.Unknown
    def film(tmdbId: Int): Answer[Option[Film]]   = Answer.Unknown
  }
  object PagesOnly {
    def apply(lookups: IdentityLookups): IdentityLookups = lookups match {
      case pages: PagesOnly => pages
      case other            => new PagesOnly(other)
    }
  }

  /** `inner`, noting whether any answer it gave was `Unknown` — a cast, overview or release day not known left unnoted:
   *  it leaves the evidence that reads it unread, never the fill waiting. */
  final class UnknownNoting(inner: IdentityLookups) extends services.identity.ForwardingIdentityLookups(inner) {
    private val sawUnknown = new java.util.concurrent.atomic.AtomicBoolean(false)
    def unknown: Boolean = sawUnknown.get()
    private def noted[A](answer: Answer[A]): Answer[A] = { if (answer == Answer.Unknown) sawUnknown.set(true); answer }
    override def detail(listing: Listing): Answer[Option[DetailFacts]]    = noted(inner.detail(listing))
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]]      = noted(inner.candidates(query))
    override def film(tmdbId: Int): Answer[Option[Film]] = noted(inner.film(tmdbId))
  }

  /** The answer a lookup's dependency names (as [[AgreementEvidence]] notes it), read from `lookups` now: a detail
   *  page of a listing `listingOf` names (one it does not reads as moved). */
  def reread(lookups: IdentityLookups, aspect: Dependency.Aspect, question: Question, listingOf: ListingKey => Option[Listing]): Option[Answer[?]] =
    (question, aspect) match {
      case (Question.VenuePage(key), Dependency.Aspect.Answer)  => listingOf(key).map(lookups.detail)
      case (Question.Candidate(query), Dependency.Aspect.Answer) => Some(lookups.candidates(query))
      case (Question.FilmRecord(film), Dependency.Aspect.Answer)   => Some(lookups.film(film))
      case (Question.FilmRecord(film), Dependency.Aspect.Release)  => Some(lookups.releaseDay(film))
      case (Question.FilmRecord(film), Dependency.Aspect.Cast)     => Some(lookups.cast(film))
      case (Question.FilmRecord(film), Dependency.Aspect.Overview) => Some(lookups.overview(film))
      case _                                                       => None
    }

  /** A family's answers that note every question still a gap, and the digest of every answer read; `alsoOnRead` sees each
   *  read first. */
  private[agreement] def recording(answers: FamilyAnswers, asked: mutable.Set[Question], reads: mutable.Map[Dependency, Long],
                                   alsoOnRead: ReadEvent => Unit = _ => ()): FamilyAnswers =
    new RecordingAnswers(answers, {
      case event @ ReadEvent.FamilyAnswered(question, answer) =>
        alsoOnRead(event)
        FamilyVerdicts.noted(answers, question, Dependency.digest(answer), answer == Answer.Unknown, asked, reads)
      case event => alsoOnRead(event)
    })
}
