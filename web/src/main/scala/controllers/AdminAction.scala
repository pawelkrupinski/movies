package controllers

import scala.concurrent.{ExecutionContext, Future}
import scala.util.Try

import play.api.mvc.*
import services.users.UserLookup

/** Session + email-allowlist gate for the app's operational/admin endpoints —
 *  the title-rules editor, `/uptime`, `/tasks`, and the `/…/debug/rehydrate`
 *  trigger, so every admin controller behaves identically. The session's user
 *  ([[SignedInUser]]) must have an email on the `ADMIN_ALLOWLIST`: 401 when
 *  nobody is signed in — no session, or one that no longer resolves (its row
 *  deleted, or revoked by a sign-out everywhere) — and 403 when somebody is but
 *  is not an admin.
 *
 *  Use as an `ActionBuilder`: `adminAction { Ok(...) }` for a no-body action, or
 *  `adminAction(parse.json) { request => ... }` when the action reads a body. */
class AdminAction(
  override val parser: BodyParser[AnyContent],
  userLookup:          UserLookup,
  adminAllowlist:      settings.AdminAllowlist
)(implicit val executionContext: ExecutionContext)
    extends ActionBuilder[Request, AnyContent] {

  override def invokeBlock[A](request: Request[A], block: Request[A] => Future[Result]): Future[Result] =
    Future.fromTry(AdminGate.admission(Try(SignedInUser(request, userLookup)), adminAllowlist.value)).flatMap {
      case AdminGate.Admission.Admitted      => block(request)
      case AdminGate.Admission.Denied(reply) => Future.successful(reply)
    }
}
