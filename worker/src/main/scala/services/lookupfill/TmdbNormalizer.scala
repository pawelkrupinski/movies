package services.lookupfill

import models.TmdbId
import services.tmdb.{FailureHistory, TmdbKind, TmdbStore}
import scala.util.control.NonFatal
import scala.util.Try

import play.api.Logging
import play.api.libs.json.{JsArray, JsObject, JsValue, Json}
import services.identity.measures.*
import clients.TmdbWire
import clients.TmdbWire.given
import services.enrichment.ImdbWire
import services.enrichment.ImdbWire.given
import services.identity.measures.TmdbFilmRecordWire.given
import services.lookupfill.TmdbMinimalWire.given
import services.identity.vocabulary.{PopularityBucket, ProseWords}
import tools.{ForwardingHttpFetch, HttpFetch, HttpReply}

/**
 * Each identity response, as it arrives, into [[TmdbStore]]'s normalized documents — read through
 * the very parsers the clients use (`TmdbResponses.rankedResults`, `personCandidates`, `creditsIn`,
 * `findMovieResults`, `ImdbClient.movieSuggestions`, `TmdbFilmRecord`), so a stored answer is
 * what the client made of the body. A response that answers no identity question is ignored.
 *
 * Failures follow the clients' own reading: a 404 on a film's record or a person's credits is an
 * answer (the clients read it as `{"crew":[]}`), on IMDb's suggestions an empty one, on IMDb's titles
 * or record of a title none; a 404 on a search or a find, and any transient failure, is no answer —
 * nothing is written, and what the store held stands. Such a failure — a 429, a timeout, the circuit open — is kept in
 * the identity history instead ([[FailureHistory]]): the answer a read went without, which an explanation of a take names.
 */
final class TmdbNormalizer(store: TmdbStore, bodies: tools.JsonBodies = new tools.JsonBodies,
                           failures: FailureHistory = FailureHistory.Discard) extends Logging {
  import TmdbStore.Partial

  /** A film body as the cut-down record reads it; the client's `Movie` and the identity answer, which read it next, are
   *  decoded from the same parse (`JsonBodies`). */
  private val minimalOf: String => TmdbMinimalWire.Body =
    bodies.decodedAlongside[TmdbMinimalWire.Body](_, TmdbNormalizer.NextReaders)

  def filed(method: String, url: String, outcome: Try[String]): Unit =
    try { failures.kept(url, outcome); TmdbFilings.ofGet(method, url, outcome, minimalOf).foreach(_.into(store)) }
    catch { case NonFatal(e) => logger.warn(s"identity store: $method ${tools.RedactedUrl(url)} not normalized: $e") }

  /** A POST's answer, filed as [[TmdbFilings.ofPost]] decides; the failure it went without kept in the history. */
  def filedPost(url: String, body: String, outcome: Try[String]): Unit =
    try {
      TmdbFilings.postFailureKey(url, body).foreach(failures.kept(_, outcome))
      TmdbFilings.ofPost(url, body, outcome, bodies.decoded[ImdbWire.Reply](_)).foreach(_.into(store))
    }
    catch { case NonFatal(e) => logger.warn(s"identity store: POST ${tools.RedactedUrl(url)} not normalized: $e") }

  /** Files the responses of film `id`'s record its store does not hold as TMDB's absent ones -- as a 404 files them -- for
   *  a record whose read kept failing ([[QuestionPolicies.RecordGiveUpFailures]]): the model then reads it filed, never
   *  pending -- the record of the response that did answer, or `Known(None)` if neither did. A response held is never
   *  overwritten (the review of 082bc97ed: a good localized response was replaced by "absent" when only the English one
   *  kept failing). */
  def recordAbsent(id: TmdbId): Unit = {
    val held = store.get(TmdbKind.Film, Seq(id.toString)).get(id.toString)
    Partial.values.filterNot(p => held.exists(_.containsKey(p.field))).foreach(p => store.filmPartial(id, p, Json.obj("crew" -> JsArray())))
  }
}

object TmdbNormalizer {

  /** The classes a film body is read as after it is filed: the client's details and the identity lookups' answer. */
  private val NextReaders: Seq[tools.JsonBodies.View[?]] =
    Seq(tools.JsonBodies.View.of[TmdbWire.Movie], tools.JsonBodies.View.of[TmdbFilmRecordWire.Answer])

  /** A `/movie/{id}` body cut to what `TmdbFilmRecord.parse` reads — title, original title and language, genre ids, release day,
   *  runtime, IMDb id, popularity (as its bucket), countries, alternative titles, the directors
   *  among the crew, the top-billed cast's names and which countries date a release of it, its cinema releases (country, year, edition) and
   *  the certificates rating it where a scale is read ([[Certificates]]) and the words its overview capitalises
   *  ([[TmdbFilmRecord.OverviewWords]]) — keeping the shape it reads them in (a `credits` block stays a `credits` block:
   *  its presence is what marks the localized response, and "directors known"). */
  def minimal(wire: TmdbMinimalWire.Body): JsValue = {
    // the whole day: a broadcast airs on it ([[services.identity.agreement.Broadcast]])
    val date = wire.releaseDate.map(d => "release_date" -> Json.toJson(d.take(10)))
    val popularity = wire.popularity.map(p => "popularity" -> Json.toJson(PopularityBucket.rounded(p)))
    val countries = wire.countries.map(cs =>
      "production_countries" -> JsArray(cs.flatMap(_.iso).map(iso => Json.obj("iso_3166_1" -> iso))))
    val alternatives = wire.alternatives.flatMap(_.titles).map(ts =>
      "alternative_titles" -> Json.obj("titles" -> JsArray(ts.flatMap(_.title).map(t => Json.obj("title" -> t)))))
    def directors(crew: Seq[TmdbFilmRecordWire.Crew]) = JsArray(crew.filter(_.job.exists(TmdbFilmRecord.DirectorJobs))
      .flatMap(c => for { job <- c.job; name <- c.name } yield Json.obj("job" -> job, "name" -> name)))
    // the top-billed cast's names, in billing order: all the cast evidence reads of it (`TmdbFilmRecord.cast`). Budget: at
    // most `TmdbFilmRecord.TopBilled` (10) names, ~15 characters each, ~300 B a stored document — on disk and in the documents
    // a prefetch holds, never on the record the model keeps per candidate
    def cast(c: JsValue) = TmdbFilmRecord.cast(Seq(Json.obj("credits" -> c))).map(names => "cast" -> JsArray(names.map(name => Json.obj("name" -> name))))
    val credits = wire.credits.map(c => "credits" -> JsObject(Seq("crew" -> directors(c.asOpt[TmdbMinimalWire.Credits].flatMap(_.crew).getOrElse(Nil))) ++ cast(c)))
    val crew    = wire.crew.map(c => "crew" -> directors(c))
    // of the release dates, what a film's record keeps (`TmdbReleaseDates.kept`): which countries date a release, never the
    // dates -- the release veto's one question (`Film.releasedIn`); the cinema releases' countries, years and editions -- the
    // years a listing's year is read against (`Film.releasesIn`); and the certificates it records where a rating scale is
    // read (`Certificates.below`), the least restrictive per country
    val kept = wire.releaseDates.map(TmdbReleaseDates.kept)
    val released = kept.flatMap(_.countries).map(TmdbFilmRecord.ReleaseCountries -> Json.toJson(_))
    val releases = kept.flatMap(_.releases).map(TmdbFilmRecord.Releases -> Json.toJson(_))
    val certificates = kept.flatMap(_.certificates).map(TmdbFilmRecord.CertificatesField -> Json.toJson(_))
    // its genres' ids, never their names: what `TmdbFilmRecord.genreBits` reads. Budget: ~3 genres of ~10 B a stored
    // document; the record the model keeps holds them as one Int (`Film.genreBits`)
    val genres = wire.genres.map(gs => "genres" -> JsArray(gs.flatMap(_.id).map(id => Json.obj("id" -> id))))
    // the words its overview capitalises, never the text: all the synopsis evidence reads of it (`TmdbFilmRecord.overview`)
    val overview = wire.overview.map(text =>
      TmdbFilmRecord.OverviewWords -> Json.toJson(ProseWords.ofDescription(Seq(text)).hashes))
    JsObject(wire.kept ++ date ++ popularity ++ countries ++ alternatives ++ credits ++ crew ++ released ++ releases ++ certificates ++ genres ++ overview)
  }
}

/** `underlying`, every response it answers also normalized into the identity store — what the
 *  pipeline's and the fill's clients fetch is filed as the model reads it, and never kept raw. */
final class NormalizingHttpFetch(underlying: HttpFetch, normalizer: TmdbNormalizer) extends ForwardingHttpFetch {
  /** What is not filed — bytes — passes straight through. */
  protected def next(url: String): HttpFetch = underlying
  protected def around[T](url: String)(call: HttpFetch => T): T = call(underlying)
  override def get(url: String): String                              = filed(url)(underlying.get(url))
  override def get(url: String, headers: Map[String, String]): String = filed(url)(underlying.get(url, headers))
  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    filedReply(url)(underlying.getReply(url, headers))
  override def postReply(url: String, body: String, contentType: String): HttpReply =
    filedPost(url, body)(underlying.postReply(url, body, contentType))
  override def post(url: String, body: String, contentType: String): String =
    filedPost(url, body)(HttpReply(underlying.post(url, body, contentType))).body

  private def filed(url: String)(call: => String): String = filedReply(url)(HttpReply(call)).body

  private def filedReply(url: String)(call: => HttpReply): HttpReply = {
    val outcome = Try(call)
    normalizer.filed("GET", url, outcome.map(_.body))
    outcome.fold(throw _, identity)
  }

  private def filedPost(url: String, body: String)(call: => HttpReply): HttpReply = {
    val outcome = Try(call)
    normalizer.filedPost(url, body, outcome.map(_.body))
    outcome.fold(throw _, identity)
  }
}
