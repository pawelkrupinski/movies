package controllers

import models.User
import play.api.mvc.{Result, Results}
import scala.util.{Failure, Success, Try}

/** [[AdminAction]]'s decision over the session lookup it has already run: let the request through or answer
 *  it. Pure: no lookup, no I/O. */
object AdminGate {

  enum Admission {
    case Admitted
    case Denied(result: Result)
  }

  /** Admitted for a signed-in user on the allowlist; 401 for nobody, 403 for somebody else, the per-user 503
   *  for a row that could not be read. Any other failure stays a failure. */
  def admission(lookup: Try[Option[User]], adminAllowlist: Set[String]): Try[Admission] =
    lookup match {
      case Success(None)                                                       => Success(Admission.Denied(Results.Unauthorized("Not logged in.")))
      case Success(Some(user)) if user.email.exists(adminAllowlist.contains)   => Success(Admission.Admitted)
      case Success(Some(_))                                                    => Success(Admission.Denied(Results.Forbidden("Not an admin.")))
      // Unreadable, not "not an admin": answered as every session lookup is.
      case Failure(e: SignedInUser.LookupFailed)                               => Success(Admission.Denied(SignedInUser.answering(throw e)))
      case Failure(e)                                                          => Failure(e)
    }
}
