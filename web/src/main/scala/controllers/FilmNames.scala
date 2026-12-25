package controllers

import models.TmdbId
import scala.concurrent.{ExecutionContext, Future}

import services.review.{ReviewSource, TmdbPosterLookup}

/** Where the films' names come from: each (TMDB id, country code) asked for, the name found (a film with none is left out),
 *  once every lookup has answered. */
trait FilmNames {
  def of(films: Seq[(TmdbId, String)]): Future[Map[(TmdbId, String), String]]
}

/** The names as TMDB gives them in each country's language, asked live and side by side; none without a TMDB key. */
final class TmdbFilmNames(tmdbPosters: Option[TmdbPosterLookup]) extends FilmNames {
  def of(films: Seq[(TmdbId, String)]): Future[Map[(TmdbId, String), String]] = {
    given ExecutionContext = ExecutionContext.parasitic
    tmdbPosters.fold(Future.successful(Map.empty[(TmdbId, String), String]))(lookup =>
      Future.sequence(films.map { case key @ (id, cc) =>
        ReviewSource.offThread(lookup.film(id, AgentJudgedCards.languageOf(cc))).map(film => film.flatMap(_.describe).map(key -> _))
      }).map(_.flatten.toMap))
  }
}
