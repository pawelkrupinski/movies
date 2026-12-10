package services.readmodel

import models.{CardId, ResolvedMovie, ResolvedRatings}

/** A read-model card with nothing but its id, title and release year: every other field empty. */
object BareResolvedMovie {
  def of(id: String, title: String, year: Option[Int] = None): ResolvedMovie =
    ResolvedMovie(
      _id = CardId(id), title = title, originalTitle = None, posterUrl = None, fallbackPosterUrls = Seq.empty,
      runtimeMinutes = None, releaseYear = year, genres = Seq.empty, countries = Seq.empty,
      directors = Seq.empty, cast = Seq.empty, synopsis = None, trailerUrls = Seq.empty,
      ratings = ResolvedRatings(None, None, None, "", None, "", None, ""), weightedRating = 0.0
    )
}
