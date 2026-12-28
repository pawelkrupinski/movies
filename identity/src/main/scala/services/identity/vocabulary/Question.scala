package services.identity.vocabulary

import models.{ImdbId, ListingKey, TmdbId, TmdbPersonId}

/**
 * One question the identity system asks an outside source, whichever part asks it: the model's gaps (a candidate
 * query, a film's record, a venue's detail page) and the agreement stage's questions (a family's search, record or
 * programme, TMDB's find of an agreed IMDb id, a record read again, a poster, a catalogue page or id).
 *
 * It names WHAT is asked, not what the answer means: the model's answers still form candidates and the agreement's
 * still vote, veto and correct. One type is what lets asking, storing, remembering non-answers, waiting and measuring
 * be told the same way for both (docs/design/identity-questions.md). A set of them is the one currency for questions
 * asked, open and waited on: the agreement stage notes, keeps and hands its own to the queue as one (step C1), which asks
 * each by its [[id]] (step C2).
 */
enum Question derives CanEqual {
  /** A model gap: a title, person, IMDb or IMDb-any-language search ([[CandidateQuery]]). */
  case Candidate(query: CandidateQuery)
  /** A model gap: a film's TMDB record (`tmdb_films`), for a film an answer names. */
  case FilmRecord(tmdbId: TmdbId)
  /** A person's TMDB record (`tmdb_people`): the films a director search's person directed and wrote, read in its walk
   *  and renewed by age as a film's record is. */
  case Person(personId: TmdbPersonId)
  /** A model gap: the detail page of a listing at a venue with detail pages (`venue_pages`). */
  case VenuePage(listing: ListingKey)
  /** An agreement question to another film database: `question` as the agreement names it (`title|<text>`,
   *  `director|<name>`, `record|<id>`, `showing|<venue>`). */
  case Family(family: VoterFamily, question: String)
  /** An agreement question: TMDB's find of an agreed IMDb id. */
  case Find(imdbId: ImdbId)
  /** An agreement question: a TMDB record read again for its release day. */
  case Record(tmdbId: TmdbId)
  /** An agreement question: a poster to hash. */
  case Poster(question: PosterQuestion)
  /** An agreement question: a catalogue page's links, or what a catalogue id maps to. */
  case Catalogue(question: CatalogueQuestion)

  def kind: QuestionKind = this match {
    case Candidate(query)                        => Question.candidateKind(query)
    case FilmRecord(_)                           => QuestionKind.FilmRecord
    case Person(_)                               => QuestionKind.Person
    case VenuePage(_)                            => QuestionKind.VenuePage
    case Family(family, question)                => Question.familyKind(s"${family.label}|$question")
    case Find(_)                                 => QuestionKind.Find
    case Record(_)                               => QuestionKind.Record
    case Poster(_)                               => QuestionKind.Poster
    case Catalogue(question)                     => question.kind
  }

  /** The id an agreement question is asked under on the queue, the form its store files or names it by:
   *  `<family>|<question>` (`FamilyAnswerStore.questionId`), `find|<imdbId>` (`TmdbStore.findId`),
   *  `tmdb|record|<tmdbId>` (what a record's filing comes as), `poster|venue|<url>` and `poster|film|<tmdbId>`
   *  ([[PosterAnswers.idOf]]), `catalogue|<source>|<id>` and `catalogue-page|<url>` (`CatalogueAnswerStore.idOf`,
   *  `pageId`) — read back by [[Question.parse]]. None for a model question: its stores name it in the country's
   *  language. */
  def id: Option[String] = this match {
    case Family(family, question)                 => Some(Question.familyId(family, question))
    case Find(imdbId)                             => Some(s"find|$imdbId")
    case Record(tmdbId)                           => Some(Question.recordId(tmdbId))
    case Poster(question)                         => Some(PosterAnswers.idOf(question))
    case Catalogue(question)                      => Some(question.questionId)
    case Candidate(_) | FilmRecord(_) | Person(_) | VenuePage(_) => None
  }
}

object Question {
  /** The id a family's question is asked under: `<family>|<question>` ([[Question.id]]). */
  def familyId(family: VoterFamily, question: String): String = s"${family.label}|$question"
  /** The id a TMDB record's filing comes as: `tmdb|record|<tmdbId>` ([[Question.id]]). */
  def recordId(film: TmdbId): String = s"tmdb|record|$film"

  /** The agreement question `id` names ([[Question.id]]), or None for an id no agreement question has. */
  def parse(id: String): Option[Question] =
    pair(id).flatMap {
      case ("find", imdbId)       => Some(Find(ImdbId(imdbId)))
      case ("tmdb", rest)         => pair(rest).collect { case ("record", tmdbId) => tmdbId.toIntOption.map(id => Record(TmdbId(id))) }.flatten
      case ("poster", rest)       => pair(rest).flatMap(posterOf)
      case ("catalogue", rest)    => pair(rest).map { case (source, of) => Catalogue(CatalogueQuestion.Id(CatalogueId(source, of))) }
      case ("catalogue-page", url) => Some(Catalogue(CatalogueQuestion.Page(url)))
      case (label, question)      => VoterFamily.values.find(_.label == label).map(Family(_, question))
    }
  private def pair(rest: String): Option[(String, String)] = rest.split("\\|", 2) match {
    case Array(first, second) => Some(first -> second)
    case _                    => None
  }
  private def posterOf(kind: (String, String)): Option[Question] = kind match {
    case ("venue", url)   => Some(Poster(PosterQuestion.Venue(url)))
    case ("film", tmdbId) => tmdbId.toIntOption.map(film => Poster(PosterQuestion.Film(TmdbId(film))))
    case _                => None
  }
  private def candidateKind(query: CandidateQuery): QuestionKind = query match {
    case CandidateQuery.Title(_)       => QuestionKind.Title
    case CandidateQuery.Director(_)    => QuestionKind.Director
    case CandidateQuery.Imdb(_)        => QuestionKind.Imdb
    case CandidateQuery.ImdbTitled(_)  => QuestionKind.ImdbTitled
    case CandidateQuery.TitleCredit(_) => QuestionKind.TitleCredit
  }
  /** A family question's kind, as the family store ages them (`FamilyAnswerStore.wanted`): by the stored id. */
  private def familyKind(id: String): QuestionKind =
    if id.contains("|record|") then QuestionKind.FamilyRecord
    else if id.contains("|showing|") then QuestionKind.FamilyShowing
    else QuestionKind.FamilySearch

  /** The families' questions among `questions`, as the family store and its askers name them. */
  def families(questions: Iterable[Question]): Set[(VoterFamily, String)] =
    questions.iterator.collect { case Family(family, question) => family -> question }.toSet

  /** The model's gaps a change of answers names: its queries, its films' records, its listings' detail pages. */
  def ofAnswersChanged(changed: AnswersChanged): Set[Question] =
    changed.queries.map(Candidate(_)) ++ changed.films.map(FilmRecord(_)) ++ changed.details.map(VenuePage(_))
}

/** Which part of the identity system asks a kind of question. */
enum QuestionSystem derives CanEqual {
  /** The model: its answers form candidates through a dependency chain. */
  case Model
  /** The agreement stage after it: its answers vote, veto or correct a take. */
  case Agreement
}

/**
 * A kind of [[Question]]: the unit a policy (store, freshness, non-answer memory, pacing) is set per.
 */
enum QuestionKind(val system: QuestionSystem) derives CanEqual {
  /** Is it the model's own kind of question (a search, a film's or a person's record, a venue page:
   *  [[QuestionSystem.Model]]), not the agreement stage's? */
  def asksTheModel: Boolean = system == QuestionSystem.Model

  case Title       extends QuestionKind(QuestionSystem.Model)
  case Director    extends QuestionKind(QuestionSystem.Model)
  case Imdb        extends QuestionKind(QuestionSystem.Model)
  case ImdbTitled  extends QuestionKind(QuestionSystem.Model)
  case TitleCredit extends QuestionKind(QuestionSystem.Model)
  case FilmRecord  extends QuestionKind(QuestionSystem.Model)
  case Person      extends QuestionKind(QuestionSystem.Model)
  case VenuePage   extends QuestionKind(QuestionSystem.Model)

  case FamilySearch  extends QuestionKind(QuestionSystem.Agreement)
  case FamilyRecord  extends QuestionKind(QuestionSystem.Agreement)
  case FamilyShowing extends QuestionKind(QuestionSystem.Agreement)
  case Find          extends QuestionKind(QuestionSystem.Agreement)
  case Record        extends QuestionKind(QuestionSystem.Agreement)
  case Poster        extends QuestionKind(QuestionSystem.Agreement)
  case CataloguePage extends QuestionKind(QuestionSystem.Agreement)
  case CatalogueId   extends QuestionKind(QuestionSystem.Agreement)
}
