package controllers

import java.nio.file.Path

import scala.util.{Failure, Success, Try}

import play.api.libs.json.{JsObject, Json}
import play.api.mvc.{Result, Results}
import services.review.{LabelsExport, ReviewAnswer}

/** What the review answer routes reply, over an answer already recorded and an export already tried. Pure: the
 *  recording and the export stay in [[ReviewAnswerController]]. */
object ReviewAnswerReply {

  def rejected(why: String): Result = Results.BadRequest(Json.obj("error" -> why))

  /** The reply to a recorded `answer`: its verdict and warnings, plus what the export did, or why it could not. */
  def recorded(answer: ReviewAnswer, exported: Try[LabelsExport.Summary], labelsPath: Path): Result = {
    val written: JsObject = exported match {
      case Success(summary) => Json.obj("exported" -> summary.render, "path" -> labelsPath.toString)
      case Failure(e)       => Json.obj("exportError" -> s"not written to $labelsPath: ${e.getMessage}")
    }
    Results.Ok(Json.obj("ok" -> true, "verdict" -> answer.verdict.code, "warnings" -> answer.warnings,
      "ref" -> answer.ref.map(_.render), "url" -> answer.ref.flatMap(_.url)) ++ written)
  }

  /** The reply to an export route: the summary, or the error. */
  def exported(exported: Try[LabelsExport.Summary], labelsPath: Path): Result =
    exported match {
      case Success(summary) => Results.Ok(Json.obj("summary" -> summary.render, "added" -> summary.added, "flipped" -> summary.flipped,
        "unchanged" -> summary.unchanged, "alreadyUsed" -> summary.alreadyUsed, "withdrawn" -> summary.withdrawn, "warnings" -> summary.warnings, "path" -> labelsPath.toString))
      case Failure(e)       => Results.InternalServerError(Json.obj("error" -> s"not written to $labelsPath: ${e.getMessage}"))
    }
}
