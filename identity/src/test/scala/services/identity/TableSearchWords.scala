package services.identity

import models.ImdbId
import services.identity.measures.IdentityMeasures
import services.identity.vocabulary.ImdbSuggestion
import services.titles.{TitleContainment, TitleNormalizer}

/** How a test film database ([[FilmTable]], `GeneratedIdentityCorpus.SyntheticLookups`) matches a query against a film's
 *  titles: as TMDB's search finds it, and as IMDb suggests it. */
final class TableSearchWords(normalizer: TitleNormalizer) {
  private def words(s: String): Set[String] = TitleContainment.tokens(normalizer.searchQuery(s)).toSet

  /** TMDB's search: every word of the query is in one of the titles. */
  def searched(query: String, titles: Seq[String]): Boolean = {
    val want = words(query)
    want.nonEmpty && titles.exists(t => want.subsetOf(words(t)))
  }

  /** IMDb's suggestions: one of the titles is the query, word for word or as the resolver keys titles. */
  def suggested(query: String, titles: Seq[String]): Boolean =
    titles.exists(t => words(t) == words(query) || IdentityMeasures.key(t) == IdentityMeasures.key(query))
}

object TableSearchWords {
  /** The IMDb id a test film of `number` is suggested under. */
  def imdbIdOf(number: Int): ImdbId = ImdbId(f"tt$number%07d")

  /** IMDb's suggestion row of a test film. */
  def suggestion(number: Int, title: String, year: Int): ImdbSuggestion = ImdbSuggestion(imdbIdOf(number), Some(title), Some(year), number)
}
