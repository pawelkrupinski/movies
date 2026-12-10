package services.review

import models.TmdbId
import java.util.Locale

import scala.util.{Failure, Success, Try}

import play.api.libs.json.Json
import services.identity.vocabulary.PosterAnswers

/**
 * A film's TMDB poster asked of TMDB live: for the dev-only review pages, when no stored read gives a candidate one — the
 * corpus does not hold the film, and its poster evidence was hashed before the paths were filed beside the hashes, or never.
 * Writes nothing: what a resolve reads (`tmdb_films`, `identity_family_answers`) is never touched, so it wakes nothing.
 * Each film's answer is kept (bounded) for the session, none for a film TMDB no longer has; a read that failed for the
 * moment (a 429, a 5xx, a timeout) is none now and not kept, so the next card asks again.
 * Never wired in production.
 */
final class TmdbPosterLookup(http: tools.HttpFetch, key: settings.TmdbApiKey) extends play.api.Logging {
  import TmdbPosterLookup.Film
  private val found = tools.BoundedCache.ofSize(TmdbPosterLookup.Kept).build[(TmdbId, String), Option[Film]]()

  /** The poster TMDB names for `tmdbId` in `language`, at the size the cards show. */
  def poster(tmdbId: TmdbId, language: Locale): Option[String] = film(tmdbId, language).flatMap(_.poster)

  /** The film as TMDB names it in `language` — its title, year and poster — from the same read as its poster. */
  def film(tmdbId: TmdbId, language: Locale): Option[Film] =
    tools.WarnedRead.option(logger, s"TMDB poster lookup of $tmdbId")(found.get((tmdbId, language.toLanguageTag), { case (id, tag) => read(id, tag) })).flatten

  private def read(tmdbId: TmdbId, tag: String): Option[Film] =
    TmdbPosterLookup.answer(Try(http.get(s"https://api.themoviedb.org/3/movie/$tmdbId?language=$tag&api_key=${key.value}", key.authorization)))
}

object TmdbPosterLookup {
  /** What TMDB's answer says of the film: its film, none for a durable refusal (the film is gone), the failure otherwise
   *  (rethrown, so the lookup keeps nothing for a read that failed for the moment). */
  private[review] def answer(body: Try[String]): Option[Film] = body match {
    case Success(text) =>
      val movie = Json.parse(text)
      Some(Film((movie \ "title").asOpt[String].filter(_.nonEmpty),
        (movie \ "release_date").asOpt[String].flatMap(_.take(4).toIntOption),
        (movie \ "poster_path").asOpt[String].map(PosterAnswers.FilmPosterBase + _)))
    case Failure(e: tools.HttpStatusException) if tools.HttpStatusException.isDurable(e.code) => None
    case Failure(e)                                                                           => throw e
  }

  final case class Film(title: Option[String], year: Option[Int], poster: Option[String]) {
    /** "Title (year)", as `identity-judgements.tsv` files a film's title. */
    def describe: Option[String] = title.map(t => t + year.fold("")(y => s" ($y)"))
  }

  /** How many films' posters a session keeps: a few pages of cards' candidates. */
  val Kept = 5000L

  /** The ids of these films' poster documents (`poster|film|<tmdbId>`) among the family answers, each to its film. */
  def answerIds(tmdbIds: Seq[TmdbId]): Map[String, TmdbId] =
    tmdbIds.map(id => PosterAnswers.idOf(services.identity.vocabulary.PosterQuestion.Film(id)) -> id).toMap

  /** The fields of a poster document that file its paths. */
  val AnswerPaths: String = PosterAnswers.Paths

  /** A film's poster document as the film's TMDB poster: the first of the paths filed beside its hashes, the one the
   *  film's country's language prefers. `None` for one filed before paths were. */
  def posterOf(d: org.bson.BsonDocument): Option[String] = PosterAnswers.pathsOf(d).headOption.map(PosterAnswers.FilmPosterBase + _)
}
