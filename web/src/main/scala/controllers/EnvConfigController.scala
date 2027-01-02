package controllers

import play.api.libs.functional.syntax.*
import play.api.libs.json.{JsObject, Json, Reads}
import play.api.mvc.*
import services.config.{EnvConfigAdmin, EnvConfigRow, FlipOutcome, TimeKnobFormat}
import tools.WireReads

/**
 * Admin page at `/admin/config` to view and flip the non-secret config knobs
 * both apps expose through [[tools.Env]]. The page renders a static shell and
 * polls `/admin/config/data`; Set/Reset are JSON POSTs that write the Mongo
 * `env_overrides` collection, which both processes consult live — so a flip
 * takes effect mid-flight (within the config refresh tick) without a restart.
 *
 * Gated by [[AdminAction]] (login session + ADMIN_ALLOWLIST), exactly like the
 * title-rules editor. Secrets never reach here — the service excludes them at
 * publish, merge, and write — so there's nothing sensitive to render.
 */
class EnvConfigController(cc: ControllerComponents, adminAction: AdminAction, config: EnvConfigAdmin, urls: SiteUrls)
    extends AbstractController(cc) {

  private given SiteUrls = urls

  def index: Action[AnyContent] = adminAction { Ok(views.html.admin.envConfig()) }

  def data: Action[AnyContent] = adminAction {
    Ok(Json.obj("rows" -> config.rows().map(rowJson)))
  }

  /** Apply an override: `{ "key": …, "value": … }`. 400 when the key is unknown
   *  or secret, or the value doesn't parse for the knob's numeric type; 503 when
   *  the override store could not be written. */
  def set: Action[JsObject] = adminAction(parse.json[JsObject]) { request =>
    val flip = request.body.as[EnvConfigController.FlipRequest]
    flipResult(config.set(flip.key, flip.value), "rejected: unknown/secret key or invalid value for its type")
  }

  /** Remove an override ("reset to default / env"): `{ "key": … }`. */
  def reset: Action[JsObject] = adminAction(parse.json[JsObject]) { request =>
    flipResult(config.reset(request.body.as[EnvConfigController.FlipRequest].key), "rejected: unknown/secret key")
  }

  private def flipResult(outcome: FlipOutcome, rejected: String): Result = outcome match {
    case FlipOutcome.Applied   => Ok(Json.obj("ok" -> true))
    case FlipOutcome.Rejected  => BadRequest(Json.obj("error" -> rejected))
    case FlipOutcome.NotStored => ServiceUnavailable(Json.obj("error" -> "not stored: the override store could not be written; nothing changed"))
  }

  private def rowJson(r: EnvConfigRow): JsObject = Json.obj(
    "key"           -> r.key,
    "kind"          -> r.kind.toString,
    "default"       -> r.default,
    "defaultHuman"  -> r.default.flatMap(TimeKnobFormat.humanize(r.key, _)),
    "override"      -> r.overrideValue,
    "overrideHuman" -> r.overrideValue.flatMap(TimeKnobFormat.humanize(r.key, _)),
    "apps"          -> r.apps.map(a => Json.obj(
      "app"          -> a.app,
      "current"      -> a.current,
      "currentHuman" -> a.current.flatMap(TimeKnobFormat.humanize(r.key, _))))
  )
}

object EnvConfigController {

  /** The wire body of a Set (`key`, `value`) or Reset (`key`) POST: a field absent or not a string reads as empty, which the service rejects. */
  final case class FlipRequest(key: String, value: String)

  given Reads[FlipRequest] = (WireReads.lenient[String]("key").map(_.getOrElse("")) and
    WireReads.lenient[String]("value").map(_.getOrElse("")))(FlipRequest.apply)
}
