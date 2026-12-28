package services.identity

import models.TmdbId
import scala.annotation.unused

import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, DetailFacts, Hit, ProseWords, Question}

/** A source's answers, one question at a time: a venue's page, a search, a film's record. */
trait FilmAnswers {
  /** Whether the listing's venue publishes a detail page the source can answer for. */
  def hasDetail(listing: Listing): Boolean
  /** The venue's own detail page for the listing. */
  def detail(listing: Listing): Answer[Option[DetailFacts]]
  /** Every film a query names. */
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]
  /** A film's own record (`TmdbFilmRecord`). */
  def film(tmdbId: TmdbId): Answer[Option[Film]]
}

/** What the evidence reads of a film's record apart from the record itself ([[FilmAnswers.film]]). */
trait RecordAspects {
  /** The day a film was released, as its record states it: `Unknown` while the record is unknown — or, in a store, while
   *  it was filed before records kept the whole day and holds only the year TMDB dated it in
   *  ([[agreement.Broadcast]] reads the day; nothing else does). */
  def releaseDay(tmdbId: TmdbId): Answer[Option[java.time.LocalDate]]
  /** A film's top-billed cast as TMDB credits it ([[TmdbFilmRecord.cast]]): what the cast evidence reads
   *  ([[CastEvidence]]), never the model. Read apart from its record, as the release day is: every candidate
   *  of every family holds a record, and only an unmatched cluster's fill reads a cast. `Known(None)` where the source
   *  does not know it — a record filed before records kept the cast — which the evidence reads as nothing to go on. */
  def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]]
  /** The words a film's TMDB descriptions capitalise — its localized and English overviews ([[TmdbFilmRecord.overview]]):
   *  what the synopsis evidence reads ([[agreement.SynopsisEvidence]]), never the model. Read apart from its record, as
   *  the cast is. `Known(None)` where the source does not know it — a record filed before records kept the overview. */
  def overview(tmdbId: TmdbId): Answer[Option[ProseWords]]
}

/** Questions asked together: announced before they are asked, a round of them answered at once ([[AnswerSource.fetch]]),
 *  and forgotten once no listing asks them. How a source numbers the films its rounds answer
 *  ([[AnswerSource.numbersFilmsByTmdbId]]) is the rounds' too: [[CandidateRounds]] reads it off the source beside the
 *  answers its rounds gathered. */
trait AnswerRounds extends AnswerSource {
  /** The questions a caller is about to ask, one by one — a source that can answer them together
   *  (in parallel, over the network) may, and serve the asks that follow from what it fetched.
   *  Every read phase begins with one, so nothing fetched for an earlier phase is served to a later. */
  def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit
  /** The asks a [[prefetch]] was for have been asked: what it fetched to answer them may go. */
  def prefetchAnswered(): Unit
  /** Questions no listing held asks any more — a source tracking what each question read may forget them. */
  def released(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[models.ListingKey]): Unit
}

/** The units of work a source's reads are scoped to: a model batch, and one resolve inside it. */
trait ReadScopes {
  /** `body` as one model batch ([[IncrementalResolver.batch]] or its take-up), handed the lookups the batch reads
   *  through: a source counting what a batch reads ([[BatchReads]], through [[TrackedLookups]]) hands its count's.
   *  Nothing else changes. */
  def inBatch[A](body: IdentityLookups => A): A
  /** `body` as one resolve of a region of the batch these lookups read, handed the lookups the resolve reads through:
   *  where a source counts the repeats of one resolve. */
  def inResolve[A](body: IdentityLookups => A): A
}

/**
 * The only non-pure input: the observations the resolver reads, all four sides of them ([[FilmAnswers]],
 * [[RecordAspects]], [[AnswerRounds]], [[ReadScopes]]) and the defaults a source keeps unless it says otherwise. Each
 * answer must be a function of its argument alone — no argument carries a venue set, a group or a previous answer —
 * which is what lets the resolver enumerate every question from the listing set up front.
 */
trait IdentityLookups extends FilmAnswers with RecordAspects with AnswerRounds with ReadScopes with VenuePages {
  /** Whether the listing's venue publishes a detail page the source can answer for. (Declared here as well as on
   *  [[FilmAnswers]] and [[VenuePages]], so a call through these lookups names them, not a port.) */
  def hasDetail(listing: Listing): Boolean
  /** The venue's own detail page for the listing. */
  def detail(listing: Listing): Answer[Option[DetailFacts]]
  def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit = ()
  /** The pages alone of a [[prefetch]]: what a source's venue pages ([[VenuePageLookups]]) are announced as. */
  final override def prefetchPages(listings: Iterable[Listing]): Unit = prefetch(Nil, Nil, listings)
  override def prefetchAnswered(): Unit = ()
  def released(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[models.ListingKey]): Unit = ()
  def inBatch[A](body: IdentityLookups => A): A = body(this)
  def inResolve[A](body: IdentityLookups => A): A = body(this)
  /** A round of questions answered together ([[AnswerSource]]): announced at once ([[prefetch]], one kind a prefetch as
   *  a store's phases expect: pages, then searches, then records), then each asked once, in the order given, through
   *  this source's own asks -- a wrapper changing a few answers changes them here too. The model's store reads a round in
   *  one batch per kind and asks its gaps live side by side (`StoredTmdbLookups`, `StoredFirstLookups`: the batch
   *  adapter); a model batch's holds every answer for the batch (`BatchAnswers`). */
  def fetch(questions: AnswerSource.Questions): AnswerSnapshot =
    IdentityLookups.fetched(questions, this, IdentityLookups.OneByOne)(detail, candidates, film)
  /** Does this source number its films by their TMDB ids — the number a TMDB-keyed feed's link names ([[FeedLink]])? A
   *  film-database family's answers number theirs as one resolve meets them (`agreement.FamilyLookups`): there a link's
   *  TMDB id names none of them, and read as a film number it denied the very film the link meant. */
  def numbersFilmsByTmdbId: Boolean = true
  def releaseDay(tmdbId: TmdbId): Answer[Option[java.time.LocalDate]] = film(tmdbId).map(_.flatMap(_.released))
  def cast(@unused tmdbId: TmdbId): Answer[Option[Seq[String]]] = Answer.Known(None) // default: a source that keeps no cast
  def overview(@unused tmdbId: TmdbId): Answer[Option[ProseWords]] = Answer.Known(None) // default: a source that keeps no overview
}

object IdentityLookups {
  /** `read` for a TMDB film's own facts (its cast, its overview): a fallback source's film has no TMDB record to read, so
   *  it answers `Known(None)` without asking. */
  def ofTmdbFilm[A](tmdbId: TmdbId)(read: => Answer[Option[A]]): Answer[Option[A]] =
    if measures.FallbackIds.isFallback(tmdbId) then Answer.Known(None) else read

  /** The answer a lookup dependency's `question` names (a receipt's read, [[vocabulary.Dependency.Lookup]]), read from `lookups`
   *  now: a venue's detail page of the listing `listingOf` names (one it does not reads as moved, `None`), a search, or one
   *  `aspect` of a film's record. A page and a search have the one aspect, [[Dependency.Aspect.Answer]]. `None` for a question no
   *  lookup reads. A function OVER the lookups, never a member a wrapper inherits: each read goes through the accessor
   *  `lookups` exposes, as a direct read does -- a harness proxy routing `overview` to its source routes it here too. */
  def reread(lookups: IdentityLookups, aspect: Dependency.Aspect, question: Question,
             listingOf: models.ListingKey => Option[Listing]): Option[Answer[?]] =
    question match {
      case Question.VenuePage(key)   => listingOf(key).map(lookups.detail)
      case Question.Candidate(query) => Some(lookups.candidates(query))
      case Question.FilmRecord(film) => Some(recordOf(lookups, film, aspect))
      case _                         => None
    }

  private def recordOf(lookups: IdentityLookups, tmdbId: TmdbId, aspect: Dependency.Aspect): Answer[?] = aspect match {
    case Dependency.Aspect.Answer   => lookups.film(tmdbId)
    case Dependency.Aspect.Release  => lookups.releaseDay(tmdbId)
    case Dependency.Aspect.Cast     => lookups.cast(tmdbId)
    case Dependency.Aspect.Overview => lookups.overview(tmdbId)
  }

  /** How a round's questions of one kind (its name, as [[Kinds]] names it) are asked: announced through
   *  the function given, then each asked through the other. */
  type Round = [Q, A] => (String, Seq[Q], Seq[Q] => Unit, Q => A) => Map[Q, A]

  /** Announced together, then each asked in turn: none announced, none asked, when there are none. */
  val OneByOne: Round = announcedThenAsked(None)

  /** Each asked in turn, announced to no one: questions whose answers are held already. */
  val Held: Round = [Q, A] => (_: String, questions: Seq[Q], _: Seq[Q] => Unit, ask: Q => A) => onPool(None, questions)(ask)

  /** Announced together, then each asked side by side on `pool`. */
  def sideBySide(pool: java.util.concurrent.ExecutorService): Round = announcedThenAsked(Some(pool))

  private def announcedThenAsked(pool: Option[java.util.concurrent.ExecutorService]): Round =
    [Q, A] => (_: String, questions: Seq[Q], announce: Seq[Q] => Unit, ask: Q => A) =>
      if questions.isEmpty then Map.empty[Q, A] else { announce(questions); onPool(pool, questions)(ask) }

  /** `ask` of each of `questions`, side by side on `pool` (one after another without one, or for one question), a
   *  failed ask's error thrown here. */
  def onPool[Q, A](pool: Option[java.util.concurrent.ExecutorService], questions: Seq[Q])(ask: Q => A): Map[Q, A] =
    pool.filter(_ => questions.size > 1).fold(questions.map(question => question -> ask(question)).toMap) { threads =>
      import scala.jdk.CollectionConverters.*
      val tasks = questions.map(question => (() => ask(question)): java.util.concurrent.Callable[A])
      questions.zip(threads.invokeAll(tasks.asJava).asScala).map { case (question, future) =>
        question -> (try future.get() catch { case e: java.util.concurrent.ExecutionException => throw Option(e.getCause).getOrElse(e) })
      }.toMap
    }

  /** A round of `questions` as one snapshot: pages (where `announcing`'s venues publish one, each page once), then
   *  searches, then records, each kind announced to `announcing` and asked through `detail`, `candidates` and `film` as
   *  `round` asks them. */
  def fetched(questions: AnswerSource.Questions, announcing: IdentityLookups, round: Round)(
      detail: Listing => Answer[Option[DetailFacts]], candidates: CandidateQuery => Answer[Seq[Hit]], film: TmdbId => Answer[Option[Film]]): AnswerSnapshot = {
    val detailed = questions.pages.map(listing => listing.key -> announcing.hasDetail(listing)).toMap
    val pages    = round(Kinds.Pages, questions.pages.filter(listing => detailed(listing.key)).distinctBy(AnswerSnapshot.Page.of),
      announcing.prefetch(Nil, Nil, _), detail)
    val searches = round(Kinds.Queries, questions.searches, announcing.prefetch(_, Nil, Nil), candidates)
    val records  = round(Kinds.Records, questions.records, announcing.prefetch(Nil, _, Nil), film)
    AnswerSnapshot(searches, records, pages.map { case (listing, answer) => AnswerSnapshot.Page.of(listing) -> answer }, detailed)
  }

  /** The kinds of question a round asks, as a take-up's log line names them. */
  object Kinds {
    val Queries = "queries"
    val Records = "film records"
    val Pages   = "detail pages"
    val All: Seq[String] = Seq(Queries, Records, Pages)
  }
}
