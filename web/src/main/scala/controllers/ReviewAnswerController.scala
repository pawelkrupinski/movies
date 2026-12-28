package controllers

import java.nio.file.Path
import java.time.Clock

import scala.util.Try

import models.Country
import play.api.Mode
import play.api.libs.json.{JsValue, Json}
import play.api.mvc.*
import services.review.*

/** Whether the review answers can be written into a labels file. */
enum LabelsFile derives CanEqual {
  case Writable, Unconfigured
}

/**
 * The dev-only review pages' writes (`/debug/review/answer`, `/export`) and the answers' history: an answer goes to
 * the local `review_answers` store and from there into `identity-judgements.tsv`. The pages themselves are
 * [[ReviewQueueController]]'s and [[AgentJudgedController]]'s. Production 404s every route here, like the rest of `/debug`.
 */
class ReviewAnswerController(cc: ControllerComponents,
                             environment: Mode,
                             // What links a film across databases at export ([[FilmIdentity.linking]]).
                             sources: Map[Country, ReviewSource],
                             answers: ReviewAnswers,
                             labelsPath: Path,
                             clock: Clock,
                             // [[LabelsFile.Unconfigured]] when no labels file was configured (`REVIEW_LABELS_FILE`): answers are kept, never written.
                             labels: LabelsFile = LabelsFile.Writable) extends AbstractController(cc) {

  private def devOnly(result: => Result): Result = DevMode.gate(environment)(result)

  /** Records one answer, and writes it into `identity-judgements.tsv` at once ([[exported]]); answers with the warnings
   *  the venues' own facts raise against it, the film it named, and what the export did — or why it could not: the
   *  answer is kept either way, and the next answer's export (or the export route) catches the file up. */
  def answer(): Action[JsValue] = Action(parse.tolerantJson) { request =>
    devOnly {
      AnswerRequest.parse(request.body, request.session.get("userId").getOrElse("dev"), clock.instant())
        .fold(ReviewAnswerReply.rejected, record)
    }
  }

  private def record(answer: ReviewAnswer): Result = {
    answers.record(answer)
    ReviewAnswerReply.recorded(answer, exported(), labelsPath)
  }

  /** Brings the checkout's `identity-judgements.tsv` up to the answers given since the last export ([[LabelsExport.exportTo]]). */
  def exportLabels(): Action[AnyContent] = Action {
    devOnly(ReviewAnswerReply.exported(exported(), labelsPath))
  }

  // Exports take turns on one writer: no lock is held across the file write.
  private val exporting = new tools.concurrent.SerialRunner

  /** The labels file brought up to every answer given: what the export did. */
  private def exported(): Try[LabelsExport.Summary] = exporting.run {
    Try {
      if labels == LabelsFile.Unconfigured then throw new IllegalStateException(ReviewAnswerController.LabelsNotConfigured)
      answers.exportTo(labelsPath, sources)
    }
  }

  /** Every answer ever given, oldest first — the store as data. */
  def history(): Action[AnyContent] = Action {
    devOnly {
      Ok(Json.toJson(answers.history().map(ReviewAnswer.historyJson)))
    }
  }
}

object ReviewAnswerController {
  val LabelsNotConfigured = "REVIEW_LABELS_FILE is not set, so no judgements file is written (start the server with scripts/review-server, " +
    "from the review worktree); the answer is kept and the next export catches the file up"
}
