package controllers

import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext, Future, blocking}

import models.Country
import services.review.{DigestItem, LabelRow, ReviewCard, ReviewCluster, ReviewDigest, TmdbPosterLookup}

/** The Agent-judged tab's cards: each take awaiting the user's word ([[ReviewDigest.pending]]) as the cluster of its
 *  listing, its film named as TMDB names it where the row files no title (asked live through `tmdbPosters`; none
 *  without a TMDB key), and each card dressed with the take, the billing's other judgements, the judge-cards evidence
 *  and the film judged. */
final class AgentJudgedCards(tmdbPosters: Option[TmdbPosterLookup]) {

  /** A film the row files no title for, named as TMDB names it in the country's language, the films asked side by side. */
  def nameFilms(pending: Seq[DigestItem]): Seq[DigestItem] = {
    val looked = tmdbPosters.fold(Map.empty[(Int, String), String])(lookup =>
      AgentJudgedCards.unnamed(pending).map { case key @ (id, cc) =>
        key -> Future(blocking(lookup.film(id, AgentJudgedCards.languageOf(cc))))(using ExecutionContext.global)
      }.flatMap { case (key, film) => Await.result(film, Duration.Inf).flatMap(_.describe).map(key -> _) }.toMap)
    AgentJudgedCards.named(pending, looked)
  }

  /** A digest card: the take awaiting the user, the billing's other judgements, its judge-cards evidence and its film. */
  def dressed(clusters: Seq[(ReviewCluster, DigestItem)], labels: Seq[LabelRow], cards: String): ReviewCard => ReviewCard = {
    val byId = clusters.map { case (cluster, item) => cluster.id -> item }.toMap
    card => byId.get(card.cluster.id).fold(card)(item =>
      card.awaiting(item, ReviewDigest.otherJudgements(labels, item), Option(ReviewDigest.judgeCard(cards, item)).filter(_.nonEmpty)))
  }
}

object AgentJudgedCards {
  /** The films (TMDB id, country code) the pending takes file no title for, each once. */
  private[controllers] def unnamed(pending: Seq[DigestItem]): Seq[(Int, String)] =
    pending.filter(_.filmTitle.isEmpty).flatMap(i => i.film.tmdb.map(_ -> i.country)).distinct

  /** The language TMDB names a country's films in. */
  private[controllers] def languageOf(countryCode: String): java.util.Locale =
    Country.byCode(countryCode).fold(java.util.Locale.UK)(_.language)

  /** `pending` with each unnamed film titled by what TMDB `looked` up for it. */
  private[controllers] def named(pending: Seq[DigestItem], looked: Map[(Int, String), String]): Seq[DigestItem] =
    pending.map(i => i.titled(i.film.tmdb.flatMap(id => looked.get(id -> i.country))))
}
