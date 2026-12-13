package services.enrichment

import models.ImdbId
import play.api.libs.json.*
import services.enrichment.OMDbClient.Candidate
import tools.{JsonScalars, JsonText, ReadOutcome}

/** The hand-lookup readers of the batch-one wire clients, frozen as they were; deleted once the proof has landed. */
object WireBatchOneFrozen {
  private val NoneErrors: Set[String] = Set("Movie not found!", "Incorrect IMDb ID.", "Too many results.")

  def searchedImdbIds(js: JsObject): Seq[ImdbId] =
    (js \ "Search").asOpt[JsArray].map(_.value.toSeq).getOrElse(Seq.empty)
      .flatMap(h => (h \ "imdbID").asOpt[String].filter(_.startsWith("tt")).map(ImdbId(_))).distinct

  def answer(url: String, js: JsObject): ReadOutcome[JsObject] =
    (js \ "Response").asOpt[String] match {
      case Some("True") => ReadOutcome.Answered(js)
      case _ =>
        (js \ "Error").asOpt[String] match {
          case Some(error) if NoneErrors.contains(error) => ReadOutcome.none(s"OMDb: $error")
          case error => ReadOutcome.unexpectedBody(url, s"OMDb error ${error.getOrElse("(none given)")}", js.toString)
        }
    }

  def candidateFrom(js: JsValue): Option[Candidate] = {
    val ok = (js \ "Response").asOpt[String].contains("True")
    (js \ "imdbID").asOpt[String].filter(_ => ok).filter(_.startsWith("tt")).map { id =>
      Candidate(
        imdbId    = ImdbId(id),
        title     = (js \ "Title").asOpt[String].getOrElse(""),
        year      = (js \ "Year").asOpt[String].flatMap(y => y.take(4).toIntOption),
        directors = OMDbClient.parseDirectors((js \ "Director").asOpt[String]))
    }
  }

  final case class FrozenMeta(imdbId: ImdbId, name: String, year: Option[Int])

  def metas(js: JsObject): ReadOutcome[Seq[JsValue]] =
    (js \ "metas").asOpt[JsArray] match {
      case Some(metas) if metas.value.isEmpty => ReadOutcome.none("Cinemeta: no metas")
      case Some(metas)                        => ReadOutcome.Answered(metas.value.toSeq)
      case None                               => ReadOutcome.unexpectedBody("u", "no 'metas' array", js.toString)
    }

  def candidate(meta: JsValue): Option[FrozenMeta] =
    for {
      id   <- (meta \ "id").asOpt[String].map(_.trim).filter(_.startsWith("tt"))
      name <- JsonScalars.text(meta \ "name")
    } yield FrozenMeta(ImdbId(id), name, (meta \ "releaseInfo").asOpt[String].flatMap(s => raw"(\d{4})".r.findFirstIn(s).map(_.toInt)))

  def graphError(body: String): (Option[Int], Option[String]) = {
    val error = JsonText.parsed(body).flatMap(js => (js \ "error").toOption)
    (error.flatMap(e => (e \ "code").asOpt[Int]), error.flatMap(e => (e \ "message").asOpt[String]))
  }

  def criticsScore(raw: String): Option[Int] =
    JsonText.parsed(raw).toSeq.flatMap(js => (js \ "criticsScore" \ "score").asOpt[JsValue].flatMap(JsonScalars.intValue)).headOption
}
