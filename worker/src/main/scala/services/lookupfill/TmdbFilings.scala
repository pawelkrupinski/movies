package services.lookupfill

import models.{ImdbId, TmdbId, TmdbPersonId}
import java.net.{URI, URLDecoder}
import java.nio.charset.StandardCharsets

import scala.util.{Failure, Success, Try}

import clients.TmdbResponses
import play.api.libs.json.{JsArray, JsValue, Json}
import services.enrichment.{ImdbClient, ImdbWire}
import services.identity.measures.Film
import services.identity.vocabulary.Hit
import services.tmdb.TmdbStore
import services.tmdb.TmdbStore.Partial
import tools.HttpStatusException

/** One document a response files into [[TmdbStore]], as a value: what [[TmdbFilings]] decides, and what the normalizer then
 *  writes (`into`, the one store call each case stands for). */
sealed trait TmdbFiling {
  def into(store: TmdbStore): Unit
}

object TmdbFiling {
  final case class Question(id: String, hits: Seq[Hit]) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.question(id, hits)
  }
  final case class People(id: String, persons: Seq[TmdbPersonId]) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.people(id, persons)
  }
  final case class Person(id: TmdbPersonId, directed: Seq[Hit], wrote: Seq[Hit]) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.person(id, directed, wrote)
  }
  final case class Suggestions(id: String, suggested: ImdbClient.Suggested) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.suggestions(id, suggested)
  }
  final case class ImdbRecord(id: String, record: Option[Film]) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.imdbRecord(id, record)
  }
  final case class ImdbTitles(id: String, titles: Seq[String]) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.imdbTitles(id, titles)
  }
  final case class FilmPartial(id: TmdbId, partial: Partial, minimal: JsValue) extends TmdbFiling {
    def into(store: TmdbStore): Unit = store.filmPartial(id, partial, minimal)
  }
}

/** What each identity response files, decided from the response alone (no store, no clock): the documents
 *  [[TmdbNormalizer]] then writes. A response that answers no identity question files nothing. `minimalOf` and `reply` read a body as its wire
 *  class (the normalizer's shared `JsonBodies`). */
object TmdbFilings {
  /** A GET's answer: a TMDB title search, person search or credits, film record, IMDb-id find, or IMDb's suggestions --
   *  a 404 (`Left`) filed as none where none is an answer. */
  def ofGet(method: String, url: String, outcome: Try[String], minimalOf: String => TmdbMinimalWire.Body): Seq[TmdbFiling] =
    if method != "GET" then Nil
    else {
      val uri  = new URI(url)
      val path = Option(uri.getPath).getOrElse("").split('/').filter(_.nonEmpty).toSeq
      val body = bodyOf(outcome)
      if Option(uri.getHost).getOrElse("") == "api.themoviedb.org" then ofTmdb(path, paramsOf(uri), body, minimalOf)
      else if url.startsWith(ImdbClient.SuggestionBase) then body.toSeq.map(answer =>
        TmdbFiling.Suggestions(TmdbStore.suggestionsId(url), answer.fold(_ => ImdbClient.Suggested(Nil, Nil), ImdbClient.suggestedInBody)))
      else Nil
    }

  /** The failure-history key of a POST to IMDb's endpoint (its query's id), none for any other POST. */
  def postFailureKey(url: String, body: String): Option[String] =
    Option.when(url == ImdbClient.Endpoint)(
      s"$url ${ImdbClient.titlesQueryId(body).orElse(ImdbClient.identityRecordId(body)).fold("")(_.value)}")

  /** A POST's answer: IMDb's titles of one title (`ImdbClient.titlesOf`), or its identity record
   *  (`ImdbClient.identityRecord`). A 404 is IMDb having no such title -- no titles, no record -- as the client reads
   *  it; any other POST, and any other failure, files nothing. */
  def ofPost(url: String, body: String, outcome: Try[String], reply: String => ImdbWire.Reply): Seq[TmdbFiling] =
    if url != ImdbClient.Endpoint then Nil
    else outcome match {
      case Success(answer) =>
        lazy val read = reply(answer)
        ImdbClient.titlesQueryId(body).toSeq.map(id => TmdbFiling.ImdbTitles(TmdbStore.imdbTitlesId(id), ImdbClient.titlesIn(read.answer))) ++
          // a reply without GraphQL data is a failed read, not IMDb saying it has no such title
          ImdbClient.identityRecordId(body).filter(_ => read.envelope.data.isDefined)
            .map(id => TmdbFiling.ImdbRecord(TmdbStore.imdbRecordId(id), ImdbClient.identityRecordIn(read.answer)))
      case Failure(e) if tools.ReadOutcome.isAbsent(e) =>
        ImdbClient.titlesQueryId(body).toSeq.map(id => TmdbFiling.ImdbTitles(TmdbStore.imdbTitlesId(id), Nil)) ++
          ImdbClient.identityRecordId(body).map(id => TmdbFiling.ImdbRecord(TmdbStore.imdbRecordId(id), None))
      case Failure(_) => Nil
    }

  private def bodyOf(outcome: Try[String]): Option[Either[Int, String]] = outcome match {
    case Success(b)                                       => Some(Right(b))
    case Failure(e: HttpStatusException) if e.code == 404 => Some(Left(404))
    case Failure(_)                                       => None
  }

  /** `uri`'s query parameters, decoded. */
  private def paramsOf(uri: URI): Map[String, String] =
    Option(uri.getRawQuery).toSeq.flatMap(_.split('&')).flatMap { pair =>
      pair.split("=", 2) match {
        case Array(k, v) => Some(k -> URLDecoder.decode(v, StandardCharsets.UTF_8))
        case Array(k)    => Some(k -> "")
        case _           => None
      }
    }.toMap

  /** A TMDB answer at `path` with `params` as the identity reads it: a title search, a person's search or credits, a
   *  film's partial record, an IMDb id's find -- a 404 (`Left`) as none where none is an answer. */
  private def ofTmdb(path: Seq[String], params: Map[String, String], body: Option[Either[Int, String]], minimalOf: String => TmdbMinimalWire.Body): Seq[TmdbFiling] =
    (path, body) match {
      case (Seq("3", "search", "movie"), Some(Right(b))) => titleSearch(params, b)
      case (Seq("3", "search", "person"), Some(Right(b))) =>
        params.get("query").toSeq.map(query => TmdbFiling.People(TmdbStore.personSearchId(query), TmdbResponses.personCandidates(b)))
      case (Seq("3", "person", id, "movie_credits"), Some(answer)) if id.forall(_.isDigit) =>
        val b = answer.getOrElse("""{"crew":[]}""")
        Seq(TmdbFiling.Person(TmdbPersonId(id.toInt), TmdbResponses.creditsIn(b, "Directing").map(TmdbIdentityLookups.hitOf), TmdbResponses.creditsIn(b, "Writing").map(TmdbIdentityLookups.hitOf)))
      case (Seq("3", "movie", id), Some(answer)) if id.forall(_.isDigit) => filmPartial(TmdbId(id.toInt), params, answer, minimalOf).toSeq
      case (Seq("3", "find", imdbId), Some(Right(b))) if params.get("external_source").contains("imdb_id") =>
        Seq(TmdbFiling.Question(TmdbStore.findId(ImdbId(imdbId)), TmdbResponses.findMovieResults(b).map(TmdbIdentityLookups.hitOf)))
      case _ => Nil
    }

  /** A title search filed by its query and language -- one narrowed by a year is no title search the identity reads. */
  private def titleSearch(params: Map[String, String], body: String): Seq[TmdbFiling] =
    if params.contains("year") then Nil
    else params.get("query").zip(params.get("language")).map { case (query, language) =>
      TmdbFiling.Question(TmdbStore.titleSearchId(language, query), TmdbResponses.rankedResults(body).map(TmdbIdentityLookups.hitOf))
    }.toSeq

  /** A film's record as the partial its `append_to_response` names: the local one (with credits), or the English
   *  one (alternative titles in en-US); none else. */
  private def filmPartial(id: TmdbId, params: Map[String, String], answer: Either[Int, String], minimalOf: String => TmdbMinimalWire.Body): Option[TmdbFiling] = {
    val append = params.getOrElse("append_to_response", "")
    val partial =
      if append.split(',').contains("credits") then Some(Partial.Local)
      else if append == "alternative_titles" && params.get("language").contains("en-US") then Some(Partial.English)
      else None
    partial.map(p => TmdbFiling.FilmPartial(id, p, answer.fold(_ => Json.obj("crew" -> JsArray()), b => TmdbNormalizer.minimal(minimalOf(b)))))
  }
}
