package controllers

import models.TmdbId
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext, Future, blocking}

import services.review.TmdbPosterLookup

/** Where the films' names come from: each (TMDB id, country code) asked for, the name found (a film with none is left out). */
trait FilmNames {
  def of(films: Seq[(TmdbId, String)]): Map[(TmdbId, String), String]
}

/** The names as TMDB gives them in each country's language, asked live and side by side; none without a TMDB key. */
final class TmdbFilmNames(tmdbPosters: Option[TmdbPosterLookup]) extends FilmNames {
  def of(films: Seq[(TmdbId, String)]): Map[(TmdbId, String), String] =
    tmdbPosters.fold(Map.empty[(TmdbId, String), String])(lookup =>
      films.map { case key @ (id, cc) =>
        key -> Future(blocking(lookup.film(id, AgentJudgedCards.languageOf(cc))))(using ExecutionContext.global)
      }.flatMap { case (key, film) => Await.result(film, Duration.Inf).flatMap(_.describe).map(key -> _) }.toMap)
}
