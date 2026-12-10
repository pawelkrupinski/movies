package services.lookupfill

import models.TmdbId
import play.api.Logging
import services.identity.*
import services.identity.measures.{Film, Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, CandidateQuery}
import services.tasks.{BulkRefreshResult, RefreshableSource, RefreshableSources}
import tools.HttpFetch

/**
 * An operator's "these TMDB films were just edited": each film's record fetched again into the model's TMDB store, then
 * every question of every family the films reach asked again, so the model re-resolves those families now — not a day
 * on, when `TmdbChangesSweep` reads the day's change list and `QuestionRenewals` finds the families' searches aged.
 *
 * A family is reached when one of its decisions takes, leans to or names as candidate one of the films, or one of its
 * listings bills, or one of its title searches asks (each folded by `fold`, the country's title key), a title the film's
 * fetched record carries: a Polish title just added on TMDB reaches the listings billing it, whose searches found nothing
 * before — a banner-decorated billing ("FOKUS: GRANICE - Bańki") through the search its peeled title asks.
 *
 * Every request goes through `fetch` (the normalizing lookup chain), asked through the lookups `lookupsOver` builds over
 * it (one set per refresh — [[TmdbFilmRefresh.liveLookups]] in production), so an answer that moved is filed
 * and wakes the model like any other (`TmdbStore.onChanged`), and one that did not writes nothing. `families` is the model's
 * ([[IdentityModelService.families]]): `None` while it is not taken up, when nothing is reached and the run says so.
 *
 * The `tmdb-films` [[RefreshableSource]]: its keys TMDB film ids.
 */
final class TmdbFilmRefresh(fetch: HttpFetch, lookupsOver: HttpFetch => IdentityLookups, families: () => Option[Seq[TmdbFilmRefresh.Family]],
                            fold: String => String)
    extends RefreshableSource with Logging {
  import TmdbFilmRefresh._

  val name: String = RefreshableSources.TmdbFilms
  val keys: String = "TMDB film ids"

  def refresh(keys: Seq[String]): BulkRefreshResult = refreshFilms(keys.flatMap(_.toIntOption.map(TmdbId(_)))).result

  def refreshFilms(films: Seq[TmdbId]): Refreshed = {
    val lookups  = lookupsOver(fetch)
    val distinct = films.distinct
    val records  = distinct.map(lookups.film)
    val held     = families()
    val reach    = Reach.decide(distinct, records, held, fold)
    val asked    = reach.queries.map(lookups.candidates)
    val result   = Refreshed(distinct.size, records.count(_.isAnswered),
      held.map(_ => Reached(reach.families, reach.queries.size, asked.count(_.isAnswered))))
    logger.info(s"identity: TMDB films ${distinct.mkString(",")} refreshed — ${result.message}")
    result
  }
}

object TmdbFilmRefresh {
  /** What a refresh asks again, decided from the films' fetched records and the families the model holds. */
  final case class Reach(families: Int, queries: Seq[CandidateQuery])

  object Reach {
    /** The families `films` reach (one of their films, or a title the records carry, folded by `fold`), and those families'
     *  questions, each once in sort order. */
    def decide(films: Seq[TmdbId], records: Seq[Answer[Option[Film]]], held: Option[Seq[Family]], fold: String => String): Reach = {
      val titles = records.flatMap {
        case Answer.Known(Some(record)) => (record.title +: (record.originalTitle.toSeq ++ record.alternativeTitles)).map(fold)
        case _                          => Nil
      }.filter(_.nonEmpty).toSet
      val ids     = films.toSet
      val reached = held.getOrElse(Nil).filter(family => family.films.exists(ids) || family.titles.exists(title => titles(fold(title))) ||
        family.queries.exists { case CandidateQuery.Title(text) => titles(fold(text)); case _ => false })
      Reach(reached.size, reached.flatMap(_.queries).distinct.sortBy(_.sortKey))
    }
  }

  /** The lookups a production refresh asks through: TMDB (by `tmdb`, over the refresh's fetch) and IMDb live, no venue
   *  detail pages, each title read once per refresh. */
  def liveLookups(tmdb: HttpFetch => clients.TmdbClient): HttpFetch => IdentityLookups =
    fetch => TmdbIdentityLookups.live(tmdb(fetch), fetch)

  /** One family as a refresh reads it: its questions, the films its decisions take, lean to or name as candidate, and
   *  its listings' titles, raw and as the model reads them. */
  final case class Family(queries: Set[CandidateQuery], films: Set[TmdbId], titles: Set[String])

  object Family {
    /** Each family of `questions` (the model's `familyQuestions`), its listings' titles read off `listings`. */
    def of(questions: Seq[(Set[CandidateQuery], Seq[ResolverDecision])], listings: Seq[Listing]): Seq[Family] = {
      val titlesOf = listings.iterator.map(listing => listing.key -> Seq(listing.rawTitle, listing.title)).toMap
      questions.map { case (queries, decisions) =>
        Family(queries, decisions.flatMap(d => d.film.toSeq ++ d.leaning.map(_.film) ++ d.candidate.map(_.film)).toSet,
          decisions.flatMap(_.members).flatMap(key => titlesOf.getOrElse(key, Nil)).toSet)
      }
    }
  }

  /** What a refresh of a model that was up reached: families, questions asked and answered. */
  final case class Reached(families: Int, questions: Int, answered: Int)

  /** What a refresh did: films asked and answered, and what it reached (none: the model was not up). */
  final case class Refreshed(films: Int, records: Int, reached: Option[Reached]) {
    def message: String =
      s"$records of $films records fetched; " +
        reached.fold("no model taken up, so no family reached")(r =>
          s"${r.families} families reached, ${r.answered} of ${r.questions} questions answered")
    def result: BulkRefreshResult = BulkRefreshResult.message(message)
  }
}
