package services.identity.vocabulary

import models.ImdbId

/** One movie row of IMDb's suggestions for a title: its `tt` id, the title it is displayed under (lower-cased and
 *  deburred as IMDb's client reads it), its year and its place in IMDb's order. */
final case class ImdbSuggestion(id: ImdbId, title: Option[String], year: Option[Int], rank: Int)

object ImdbSuggestion {
  /** How many of IMDb's movie suggestions the identity resolver follows — the old pipeline's director rung read as many. */
  val Followed = 5

  /** The ids of IMDb's first [[Followed]] movie suggestions, in its order. */
  def followed(movies: Seq[ImdbSuggestion]): Seq[ImdbId] = movies.map(_.id).distinct.take(Followed)
}
