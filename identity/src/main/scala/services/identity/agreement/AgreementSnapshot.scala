package services.identity.agreement

import models.{ImdbId, TmdbId}
import java.util.concurrent.ConcurrentHashMap

import services.identity.{BatchAnswers, ForwardingIdentityLookups, IdentityLookups}
import services.identity.vocabulary.{Answer, CatalogueAnswers, CatalogueHit, CatalogueId, CatalogueQuestion, Dependency, PosterAnswers,
  PosterHash, PosterQuestion, ProseWords, Question, VoterFamily}

/**
 * ONE APPLY'S ANSWERS (docs/design/resolver-answer-snapshot.md, stage 4): every family answer, poster, catalogue answer,
 * TMDB search and record (with its release day, cast and overview) and TMDB find of an IMDb id the agreement stage reads
 * in one unit of work -- an apply, or one listing's questions
 * ([[AgreementPipeline.questionsOf]]) -- each read of its source ONCE and held for it, so every reader of that unit reads
 * one version: a verdict's decision and the check of a kept verdict's receipt ([[AgreementEvidence.reread]]), a take's
 * posters, a correction's programmes. Before, a receipt was checked by reading the store again, and an answer filed
 * between a decision and the check of another verdict that read it gave the one apply two versions of it.
 *
 * An answer filed meanwhile moves the families' version ([[AnswerChanges]]), which the next apply reads afresh: a new
 * snapshot. An inline ask ([[InlineAsker]]) is the apply's own fetch round: what it asked is read again once it was
 * asked ([[refetched]]). Safe to read from any thread: each question's first answer read is the one every reader gets.
 */
private[agreement] final class AgreementSnapshot(sources: Map[VoterFamily, FamilyAnswers], posterSource: PosterAnswers,
                                                 catalogueSource: CatalogueAnswers, tmdbOfSource: ImdbId => Answer[Option[TmdbId]],
                                                 tmdbSource: Option[IdentityLookups] = None) {
  private val held  = new ConcurrentHashMap[Any, AnyRef]()

  /** `key`'s one answer in this snapshot: the one held, else `read` now, kept unless another reader kept one first. */
  private def once[A <: AnyRef](key: Any)(read: => A): A = {
    // `held` takes any answer under any key: the one cast, `key` naming what `A` is
    Option(held.get(key)).getOrElse {
      val now = read
      Option(held.putIfAbsent(key, now)).getOrElse(now)
    }.asInstanceOf[A]
  }

  /** Each family's answers, as this snapshot holds them. */
  lazy val families: Map[VoterFamily, FamilyAnswers] = sources.map { case (family, answers) => family -> new AgreementSnapshot.Held(answers, this) }
  /** The families in their order: the order their verdicts and searches are read in. */
  lazy val familiesInOrder: Seq[(VoterFamily, FamilyAnswers)] = families.toSeq.sortBy(_._1.ordinal)

  /** The posters' hashes, as this snapshot holds them. */
  val posters: PosterAnswers = new PosterAnswers {
    def venue(url: String): Answer[Option[PosterHash]] = once(Question.Poster(PosterQuestion.Venue(url)))(posterSource.venue(url))
    def film(tmdbId: TmdbId): Answer[Seq[PosterHash]]     = once(Question.Poster(PosterQuestion.Film(tmdbId)))(posterSource.film(tmdbId))
    override def unread(question: PosterQuestion): Boolean =
      once(AgreementSnapshot.Unread(question))(java.lang.Boolean.valueOf(posterSource.unread(question))).booleanValue
    override def fresh(question: PosterQuestion): Boolean =
      once(AgreementSnapshot.Fresh(Question.Poster(question)))(java.lang.Boolean.valueOf(posterSource.fresh(question))).booleanValue
  }

  /** The catalogue's answers, as this snapshot holds them. */
  val catalogue: CatalogueAnswers = new CatalogueAnswers {
    def linked(page: String): Answer[Seq[CatalogueId]]     = once(Question.Catalogue(CatalogueQuestion.Page(page)))(catalogueSource.linked(page))
    def mapped(id: CatalogueId): Answer[Seq[CatalogueHit]] = once(Question.Catalogue(CatalogueQuestion.Id(id)))(catalogueSource.mapped(id))
  }

  /** The TMDB film TMDB finds by an IMDb id, as this snapshot holds it. */
  val tmdbOf: ImdbId => Answer[Option[TmdbId]] = imdb => once(Question.Find(imdb))(tmdbOfSource(imdb))

  /** TMDB's searches and records, as this snapshot holds them: each search and record once ([[BatchAnswers]]), and each
   *  record's release day, cast and overview once. */
  lazy val tmdb: Option[IdentityLookups] = tmdbSource.map(lookups => new AgreementSnapshot.HeldRecords(new BatchAnswers(lookups), this))

  /** `listedOn`'s answers, whose site lists the venues' programmes ([[VenueListings]]): none where no family is. */
  def programmes(listedOn: Option[VoterFamily]): Option[FamilyAnswers] = listedOn.flatMap(families.get)

  /** `family`'s answer to `question`, as [[AgreementEvidence.recording]] names it (`title|…`, `director|…`, `record|…`,
   *  `showing|…`); None for a family not asked, or a question named otherwise. */
  def answerOf(family: VoterFamily, question: String): Option[Answer[?]] = families.get(family).flatMap { answers =>
    question.split("\\|", 2) match {
      case Array("title", text)    => Some(answers.titled(text))
      case Array("director", text) => Some(answers.directedBy(text))
      case Array("record", text)   => Some(answers.record(text))
      case Array("showing", text)  => Some(answers.showing(text))
      case _                       => None
    }
  }
  /** Is `family`'s answer to `question` still fresh? [[AgreementSnapshot.Freshness.NotAsked]] for a family not asked. */
  def freshOf(family: VoterFamily, question: String): AgreementSnapshot.Freshness =
    families.get(family).fold[AgreementSnapshot.Freshness](AgreementSnapshot.Freshness.NotAsked)(answers =>
      if (answers.fresh(question)) AgreementSnapshot.Freshness.Fresh else AgreementSnapshot.Freshness.Stale)

  /** `questions` were just asked ([[InlineAsker]]): each is read again from its source by the next reader. */
  def refetched(questions: Iterable[Question]): Unit = questions.foreach { question =>
    held.remove(question)
    held.remove(AgreementSnapshot.Fresh(question))
    question match {
      case Question.Poster(poster) => held.remove(AgreementSnapshot.Unread(poster))
      case _                       => ()
    }
  }

  private[agreement] def held[A <: AnyRef](key: Any)(read: => A): A = once(key)(read)
  private[agreement] def familyAnswer[A <: AnyRef](family: VoterFamily, question: String)(read: => A): A = once(Question.Family(family, question))(read)
  private[agreement] def familyFresh(family: VoterFamily, question: String)(read: => Boolean): Boolean =
    once(AgreementSnapshot.Fresh(Question.Family(family, question)))(java.lang.Boolean.valueOf(read)).booleanValue
}

private[agreement] object AgreementSnapshot {
  /** Whether a family's answer to a question is still fresh, stale, or the family was never asked. */
  enum Freshness {
    case Fresh, Stale, NotAsked
  }

  /** Whether `question`'s answer is still fresh: held apart from the answer, as a reader may ask either. */
  private final case class Fresh(question: Question)
  /** Whether a poster was given up on. */
  private final case class Unread(question: PosterQuestion)
  /** A TMDB record's aspect beside its film ([[services.identity.vocabulary.Dependency.Aspect]]). */
  private final case class RecordAspect(aspect: Dependency.Aspect, tmdbId: TmdbId)

  /** A snapshot over `sources`' families, posters, catalogue and finds. */
  def of(sources: AgreementSources.FamilySource & AgreementSources.PosterSource & AgreementSources.CatalogueSource,
         tmdbOf: ImdbId => Answer[Option[TmdbId]], tmdb: Option[IdentityLookups]): AgreementSnapshot =
    new AgreementSnapshot(sources.families, sources.posters, sources.catalogue, tmdbOf, tmdb)

  /** TMDB's records' release day, cast and overview held in `snapshot` beside the searches and films `inner` holds. */
  private final class HeldRecords(inner: IdentityLookups, snapshot: AgreementSnapshot) extends ForwardingIdentityLookups(inner) {
    override def releaseDay(tmdbId: TmdbId): Answer[Option[java.time.LocalDate]] =
      snapshot.held(RecordAspect(Dependency.Aspect.Release, tmdbId))(inner.releaseDay(tmdbId))
    override def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]] = snapshot.held(RecordAspect(Dependency.Aspect.Cast, tmdbId))(inner.cast(tmdbId))
    override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]] =
      snapshot.held(RecordAspect(Dependency.Aspect.Overview, tmdbId))(inner.overview(tmdbId))
  }

  /** A family's answers held in `snapshot`, under the questions that name them
   *  ([[FamilyKeys.AnswerKey.question]]). */
  private final class Held(inner: FamilyAnswers, snapshot: AgreementSnapshot) extends FamilyAnswers {
    val family: VoterFamily = inner.family
    def titled(text: String): Answer[Seq[SourceHit]]     = snapshot.familyAnswer(family, FamilyKeys.Titled(family, text).question)(inner.titled(text))
    def directedBy(name: String): Answer[Seq[SourceHit]] = snapshot.familyAnswer(family, FamilyKeys.Directed(family, name).question)(inner.directedBy(name))
    def record(id: String): Answer[Option[SourceRecord]] = snapshot.familyAnswer(family, FamilyKeys.Record(family, id).question)(inner.record(id))
    override def showing(venue: String): Answer[Seq[Showing]] = snapshot.familyAnswer(family, FamilyKeys.Programme(family, venue).question)(inner.showing(venue))
    override def fresh(question: String): Boolean = snapshot.familyFresh(family, question)(inner.fresh(question))
  }
}
