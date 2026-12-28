package services.identity.agreement

import models.{ImdbId, TmdbId}
import scala.collection.mutable

import services.identity.{AnswerSource, IdentityLookups}
import services.identity.measures.{Film, IdentityMeasures, Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, DetailFacts, Hit, ProseWords, Question}

/** The lookups through `via` as `held` holds them, each answer read noted in `receipt` by the digest of what it read
 *  ([[Dependency.digest]]): a decision's view, made for it alone, each of its resolver's candidate rounds -- the
 *  pages' presence, the pages, the searches, the records -- held whole before it is asked ([[HeldRoundLookups]]), so a
 *  round not held yet is read in one, as a family's resolve's are ([[FamilyLookups]]). */
private[agreement] final class HeldLookups(held: HeldAnswers, via: Dependency.Via, receipt: mutable.Map[Dependency, Long])
    extends HeldRoundLookups[HeldAnswers.Key[?]](held.hold) {
  import HeldLookups.*

  private val gaps = mutable.Set.empty[Question]
  /** The pages, searches and records it gave `Unknown`, as the questions they are: what a reader of them waits on. A cast,
   *  overview or release day not known leaves the evidence that reads it unread, never the reader waiting. */
  def unanswered: Set[Question] = gaps.toSet
  /** Was any page, search or record it gave `Unknown` ([[unanswered]])? */
  def unknown: Boolean = gaps.nonEmpty
  private def noted[A](key: NotedKey[A]): Answer[A] = {
    val answer = held(key)
    key.dependency.foreach(receipt(_) = Dependency.digest(answer))
    answer
  }
  private def gapNoted[A](key: NotedKey[A]): Answer[A] = {
    val answer = noted(key)
    if answer == Answer.Unknown then gaps += key.question
    answer
  }
  /** `id`'s record, release day and cast as held: what a decision reads of them, by name ([[film]], [[releaseDay]], [[cast]]). */
  def record(id: TmdbId): Answer[Option[Film]]                   = gapNoted(Record(via, id))
  def dayOf(id: TmdbId): Answer[Option[java.time.LocalDate]]     = noted(Release(via, id))
  def castOf(id: TmdbId): Answer[Option[Seq[String]]]            = noted(Cast(via, id))

  def hasDetail(listing: Listing): Boolean                    = held(HasPage(via, listing))
  def detail(listing: Listing): Answer[Option[DetailFacts]]   = gapNoted(Page(via, listing))
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]     = gapNoted(Search(via, query))
  def film(tmdbId: TmdbId): Answer[Option[Film]]                 = record(tmdbId)
  override def releaseDay(tmdbId: TmdbId): Answer[Option[java.time.LocalDate]] = dayOf(tmdbId)
  override def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]]                = castOf(tmdbId)
  override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]]             = noted(Overview(via, tmdbId))

  protected def presenceOf(listing: Listing): HeldAnswers.Key[?] = HasPage(via, listing)
  protected def roundOf(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Iterable[HeldAnswers.Key[?]] =
    details.map(Page(via, _)) ++ queries.map(Search(via, _)) ++ films.map(Record(via, _))

  /** TMDB's own vote on the no-match `decision`: the film it leans to, else the best-ranked candidate it weighed -- its
   *  record as these lookups read it (the verdict's receipt), so it links to a family's pick by facts as well as by ids. */
  def voteOn(decision: ResolverDecision): Option[SourceRecord] =
    decision.leaning.orElse(decision.candidate).map { vote =>
      val ids = SourceRecord.ofLeaning(vote)
      record(vote.film).answered.flatten.fold(ids)(film => SourceRecord(film,
        ids.crossIds ++ IdentityMeasures.imdbId(film.imdbNumber).map("imdb" -> _.value)))
    }
}

/** TMDB's and the venues' lookups as a decision reads them in rounds ([[HeldAnswers]]): each question a key, read through
 *  `via` -- TMDB's lookups as the apply's answers hold them, or the venues' -- by the decision's orchestrator once
 *  ([[fetched]], then [[LookupKey.readIn]]), and noted in the decision's receipt -- the one way a decision of the stage
 *  notes a lookup it read ([[HeldLookups]]). */
private[agreement] object HeldLookups {
  /** One question of a lookup through `via`; `dependency`, how a receipt names what it read -- none for a page's presence,
   *  which no receipt names. */
  sealed trait LookupKey[A] extends HeldAnswers.SourcedKey[A, KeySource] {
    def via: Dependency.Via
    def readFrom(lookups: IdentityLookups): A
    def dependency: Option[Dependency]
    final def readIn(source: KeySource): A = readFrom(source.lookups(via))
  }
  /** A lookup's answer to `question`, noted under `aspect`. */
  sealed trait NotedKey[A] extends LookupKey[Answer[A]] {
    def aspect: Dependency.Aspect
    def question: Question
    final def dependency: Option[Dependency] = Some(Dependency.Lookup(via, aspect, question))
  }
  /** A film record's aspect, `id`'s: what the apply's TMDB reads track ([[TmdbReadTracking.record]]). */
  sealed trait RecordKey[A] extends NotedKey[A] {
    def id: TmdbId
    final def question: Question = Question.FilmRecord(id)
  }

  final case class HasPage(via: Dependency.Via, listing: Listing) extends LookupKey[Boolean] {
    def readFrom(lookups: IdentityLookups): Boolean = lookups.hasDetail(listing)
    def dependency: Option[Dependency]              = None
  }
  final case class Page(via: Dependency.Via, listing: Listing) extends NotedKey[Option[DetailFacts]] {
    def aspect: Dependency.Aspect = Dependency.Aspect.Answer
    def question: Question        = Question.VenuePage(listing.key)
    def readFrom(lookups: IdentityLookups): Answer[Option[DetailFacts]] = lookups.detail(listing)
  }
  final case class Search(via: Dependency.Via, query: CandidateQuery) extends NotedKey[Seq[Hit]] {
    def aspect: Dependency.Aspect = Dependency.Aspect.Answer
    def question: Question        = Question.Candidate(query)
    def readFrom(lookups: IdentityLookups): Answer[Seq[Hit]] = lookups.candidates(query)
  }
  final case class Record(via: Dependency.Via, id: TmdbId) extends RecordKey[Option[Film]] {
    def aspect: Dependency.Aspect = Dependency.Aspect.Answer
    def readFrom(lookups: IdentityLookups): Answer[Option[Film]] = lookups.film(id)
  }
  final case class Release(via: Dependency.Via, id: TmdbId) extends RecordKey[Option[java.time.LocalDate]] {
    def aspect: Dependency.Aspect = Dependency.Aspect.Release
    def readFrom(lookups: IdentityLookups): Answer[Option[java.time.LocalDate]] = lookups.releaseDay(id)
  }
  final case class Cast(via: Dependency.Via, id: TmdbId) extends RecordKey[Option[Seq[String]]] {
    def aspect: Dependency.Aspect = Dependency.Aspect.Cast
    def readFrom(lookups: IdentityLookups): Answer[Option[Seq[String]]] = lookups.cast(id)
  }
  final case class Overview(via: Dependency.Via, id: TmdbId) extends RecordKey[Option[ProseWords]] {
    def aspect: Dependency.Aspect = Dependency.Aspect.Overview
    def readFrom(lookups: IdentityLookups): Answer[Option[ProseWords]] = lookups.overview(id)
  }

  /** A round's lookups (`keys`, among others) through TMDB fetched together ([[IdentityLookups.fetch]]: pages, then
   *  searches, then records, as a store's phases expect them -- the apply's answers then hold each, read once), and its
   *  searches, records and finds of IMDb ids ([[HeldAnswers.Found]]) noted among the apply's TMDB reads (its `tmdbReads`), as reading them outside a decision tracks them: what a source
   *  does before it reads them one by one. The venues' pages are read as they are met, as the venues answer them. A round
   *  of none of these (a verdict's or a correction's own keys, the families') makes no round of lookups. */
  def fetched(keys: Seq[HeldAnswers.Key[?]], source: KeySource): Unit = Round.of(keys).foreach(fetchedRound(_, source))

  private def fetchedRound(round: Round, source: KeySource): Unit = {
    if !round.tmdb.isEmpty then { source.lookups(Dependency.Via.Tmdb).fetch(round.tmdb): Unit }
    round.searches.foreach(source.tmdbReads.queried)
    round.records.foreach(source.tmdbReads.record)
    round.finds.foreach(source.tmdbReads.find)
  }

  /** What `read` comes to over TMDB's lookups as `held` holds them ([[HeldLookups]]) -- none while a page, search or
   *  record it read is a gap, those named as the questions it waits on -- with what it read: a function of `held`,
   *  decided in rounds by its orchestrator (the evidence nodes a fill weighs, [[VerdictSource.nodes]]; a cluster's
   *  candidates, [[ClusterCandidates.read]]). */
  def knownIn[A](held: HeldAnswers)(read: IdentityLookups => A): Noted[Option[A]] = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val tmdb    = new HeldLookups(held, Dependency.Via.Tmdb, receipt)
    val value   = read(tmdb)
    Noted(Option.unless(tmdb.unknown)(value), tmdb.unanswered, receipt.toMap)
  }

  /** [[knownIn]] decided in rounds, each key read of `source` once ([[KeySource.read]]). */
  def knownRead[A](source: KeySource)(read: IdentityLookups => A): Noted[Option[A]] =
    HeldAnswers.rounds(KeySource.read(source))(knownIn(_)(read))._1

  /** A round's lookups: the questions TMDB is asked, and the searches, records and finds of IMDb ids it reads. */
  private[agreement] final case class Round(tmdb: AnswerSource.Questions, searches: Seq[CandidateQuery], records: Seq[TmdbId],
                                           finds: Seq[ImdbId] = Nil)
  private[agreement] object Round {
    /** Is `key` a lookup or a find a round of lookups reads? */
    private def reads(key: HeldAnswers.Key[?]): Boolean = key match {
      case _: LookupKey[?] | _: HeldAnswers.Found => true
      case _                                      => false
    }
    /** `keys`' round of lookups: none where no key is a lookup or a find -- most rounds (a kept verdict's receipt checks,
     *  a correction's own keys, the families'), which make no round of questions. */
    def of(keys: Seq[HeldAnswers.Key[?]]): Option[Round] = Option.when(keys.exists(reads)) {
      val lookups = keys.collect { case key: LookupKey[?] => key }
      val tmdb    = lookups.filter(_.via == Dependency.Via.Tmdb)
      Round(AnswerSource.Questions(tmdb.collect { case Page(_, listing) => listing }, tmdb.collect { case Search(_, query) => query },
          tmdb.collect { case Record(_, id) => id }),
        lookups.collect { case Search(_, query) => query }, lookups.collect { case record: RecordKey[?] => record.id },
        keys.collect { case HeldAnswers.Found(imdb) => imdb })
    }
  }
}
