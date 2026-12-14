package services.lookupfill

import clients.TmdbJson
import play.api.libs.json.{JsArray, JsObject, JsValue, Json}
import services.identity.measures.*
import services.identity.vocabulary.{PopularityBucket, ProseWords}

/** The hand-lookup `TmdbNormalizer.minimal`, frozen as it was before the wire rewrite, for its equivalence proof. Delete once landed. */
object TmdbMinimalFrozen {

  /** A `/movie/{id}` body cut to what `TmdbFilmRecord.parse` reads — title, original title and language, genre ids, release day,
   *  runtime, IMDb id, popularity (as its bucket), countries, alternative titles, the directors
   *  among the crew, the top-billed cast's names and which countries date a release of it, its cinema releases (country, year, edition) and
   *  the certificates rating it where a scale is read ([[Certificates]]) and the words its overview capitalises
   *  ([[TmdbFilmRecord.OverviewWords]]) — keeping the shape it reads them in (a `credits` block stays a `credits` block:
   *  its presence is what marks the localized response, and "directors known"). */
  def minimal(body: JsValue): JsValue = {
    val keep = Seq("title", "original_title", "original_language", "runtime", "imdb_id", "origin_country", "tagline")
      .flatMap(k => (body \ k).toOption.map(k -> _))
    // the whole day: a broadcast airs on it ([[services.identity.agreement.Broadcast]])
    val date = (body \ "release_date").asOpt[String].map(d => "release_date" -> Json.toJson(d.take(10)))
    val popularity = (body \ "popularity").asOpt[Double].map(p => "popularity" -> Json.toJson(PopularityBucket.rounded(p)))
    val countries = (body \ "production_countries").asOpt[Seq[JsValue]].map(cs =>
      "production_countries" -> JsArray(cs.flatMap(c => (c \ "iso_3166_1").asOpt[String]).map(iso => Json.obj("iso_3166_1" -> iso))))
    val alternatives = (body \ "alternative_titles" \ "titles").asOpt[Seq[JsValue]].map(ts =>
      "alternative_titles" -> Json.obj("titles" -> JsArray(ts.flatMap(t => (t \ "title").asOpt[String]).map(t => Json.obj("title" -> t)))))
    def directors(crew: Seq[JsValue]) = JsArray(TmdbJson.crewWith(crew, TmdbFilmRecord.DirectorJobs)
      .flatMap(c => for { job <- (c \ "job").asOpt[String]; name <- (c \ "name").asOpt[String] } yield Json.obj("job" -> job, "name" -> name)))
    // the top-billed cast's names, in billing order: all the cast evidence reads of it (`TmdbFilmRecord.cast`). Budget: at
    // most `TmdbFilmRecord.TopBilled` (10) names, ~15 characters each, ~300 B a stored document — on disk and in the documents
    // a prefetch holds, never on the record the model keeps per candidate
    def cast(c: JsValue) = TmdbFilmRecord.cast(Seq(Json.obj("credits" -> c))).map(names => "cast" -> JsArray(names.map(name => Json.obj("name" -> name))))
    val credits = (body \ "credits").toOption.map(c => "credits" -> JsObject(Seq("crew" -> directors((c \ "crew").asOpt[Seq[JsValue]].getOrElse(Nil))) ++ cast(c)))
    val crew    = (body \ "crew").asOpt[Seq[JsValue]].map(c => "crew" -> directors(c))
    // which countries date a release, never the dates: the release veto's one question (`Film.releasedIn`)
    val released = (body \ "release_dates").toOption.map(block => TmdbFilmRecord.ReleaseCountries -> Json.toJson(TmdbFilmRecord.releaseCountries(block)))
    // and the cinema releases' countries, years and editions: the years a listing's year is read against (`Film.releasesIn`)
    val releases = (body \ "release_dates").toOption.map(block => TmdbFilmRecord.Releases -> Json.toJson(TmdbFilmRecord.releases(block)))
    // and the certificates it records where a rating scale is read (`Certificates.below`): the least restrictive per country
    val certificates = (body \ "release_dates").toOption.flatMap(Certificates.ofReleaseDates).map(TmdbFilmRecord.CertificatesField -> Json.toJson(_))
    // its genres' ids, never their names: what `TmdbFilmRecord.genreBits` reads. Budget: ~3 genres of ~10 B a stored
    // document; the record the model keeps holds them as one Int (`Film.genreBits`)
    val genres = (body \ "genres").asOpt[Seq[JsValue]].map(gs => "genres" -> JsArray(gs.flatMap(g => (g \ "id").asOpt[Int]).map(id => Json.obj("id" -> id))))
    // the words its overview capitalises, never the text: all the synopsis evidence reads of it (`TmdbFilmRecord.overview`)
    val overview = (body \ "overview").asOpt[String].map(text =>
      TmdbFilmRecord.OverviewWords -> Json.toJson(ProseWords.ofDescription(Seq(text)).hashes))
    JsObject(keep ++ date ++ popularity ++ countries ++ alternatives ++ credits ++ crew ++ released ++ releases ++ certificates ++ genres ++ overview)
  }
}
