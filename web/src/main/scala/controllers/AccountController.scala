package controllers

import scala.util.Try

import play.api.Logging
import play.api.libs.json.Json
import play.api.mvc.*
import services.users.{AccountDeletion, UserLookup}

/** `DELETE /api/me`: the signed-in visitor's account, gone. */
class AccountController(cc: ControllerComponents, accountDeletion: AccountDeletion, userLookup: UserLookup)
  extends AbstractController(cc) with Logging {

  /** Hard-delete the user's row + state row, drop their session.
   *  GDPR-aligned: after this call we hold no row keyed by this user's
   *  id. The browser's localStorage is left alone — it's per-device, the
   *  user can clear it themselves; we don't have a server-side handle to
   *  do it.
   *
   *  Anonymous → 401. Authenticated → delete both rows (via the shared
   *  `AccountDeletion`, same path Facebook's callback uses) + return 204
   *  with the session cleared. The response carries no body so a fetch
   *  call doesn't need a parser. A store that could not delete is a 503
   *  with the session kept: a 204 is the visitor's word that nothing is left. */
  def deleteAccount(): Action[AnyContent] = Action { request =>
    SignedInUser.forUserId(request, userLookup) { userId =>
      val outcome = Try(accountDeletion.delete(userId))
      outcome.failed.foreach(e => logger.error(s"Account deletion of $userId failed: ${e.getMessage}"))
      AccountController.reply(outcome)
    }
  }
}

object AccountController {

  /** The reply to a deletion tried: 204 with the session cleared, or 503 with it kept. */
  def reply(outcome: Try[Unit]): Result =
    outcome.fold(_ => Results.ServiceUnavailable(Json.obj("error" -> "account could not be deleted — retry")),
                 _ => Results.NoContent.withNewSession)
}
