package controllers

import scala.util.Try

import models.User
import play.api.Logging
import play.api.libs.json.{JsValue, Json}
import play.api.mvc.*
import services.auth.{AuthExchangeCodes, NativeTokenVerifier, OauthAccounts}
import services.users.UserRepository

/**
 * The native apps' sign-in: a provider token in (`POST /auth/token`) and the one-shot code their
 * `kinowo://` deep link carried back from a browser flow (`POST /auth/exchange`), each answered with the
 * user plus a fresh session cookie — `PerUserResponse`, like every response here that names someone.
 * The browser's own flow is [[OauthSignInController]]'s; what they share is [[SignInFlow]].
 */
class NativeSignInController(
  cc:            ControllerComponents,
  userRepository: UserRepository,
  // The account a provider's profile signs in as.
  accounts:      OauthAccounts,
  exchangeCodes: AuthExchangeCodes,
  clock:         java.time.Clock,
  // Who a native app's provider token names (`POST /auth/token`).
  nativeTokens:  NativeTokenVerifier = NativeTokenVerifier.Unconfigured
) extends AbstractController(cc) with Logging {

  /** Native sign-in: a provider token in, the user plus a session cookie out —
   *  `PerUserResponse`, like every response here that names someone. */
  def token(): Action[JsValue] = Action(parse.json) { request => PerUserResponse(signInWithToken(request.body)) }

  private def signInWithToken(body: JsValue): Result =
    NativeSignInController.tokenRequest(body).fold(identity, signIn)

  private def signIn(request: NativeSignInController.TokenRequest): Result = {
    val profile = Try(nativeTokens.profile(request.provider, request.token, request.fullName, request.redirectUri))
    profile.failed.foreach(e => logger.warn(s"Token validation failed for ${request.provider}: ${e.getMessage}", e))
    profile.fold(
      _ => Unauthorized(Json.obj("error" -> SignInFlow.TokenRejected)),
      SignInFlow.signIn(accounts, request.provider, _, clock.instant(), failed = InternalServerError(Json.obj("error" -> "Couldn't complete sign-in.")))(SignInFlow.signedInJson))
  }

  def exchange(): Action[JsValue] = Action(parse.json) { request => PerUserResponse(redeemExchangeCode(request.body)) }

  private def redeemExchangeCode(body: JsValue): Result = {
    val user = for {
      userId <- (body \ "code").asOpt[String].flatMap(exchangeCodes.redeem(_, verifier = (body \ "verifier").asOpt[String]))
                  .toRight("invalid or expired code")
      user   <- userRepository.findById(userId).toRight("user not found")
    } yield user
    user.fold(error => Unauthorized(Json.obj("error" -> error)), SignInFlow.signedInJson)
  }
}

object NativeSignInController {

  /** A native sign-in body's provider and token, and the optional name and redirect URI that ride with them. */
  final case class TokenRequest(provider: String, token: String, fullName: Option[String], redirectUri: Option[String])

  /** `body` as a [[TokenRequest]], or the 400 for the field it lacks. */
  def tokenRequest(body: JsValue): Either[Result, TokenRequest] =
    ((body \ "provider").asOpt[String], (body \ "token").asOpt[String]) match {
      case (None, _) => Left(Results.BadRequest(Json.obj("error" -> "missing provider")))
      case (_, None) => Left(Results.BadRequest(Json.obj("error" -> "missing token")))
      case (Some(provider), Some(token)) =>
        Right(TokenRequest(provider, token, (body \ "fullName").asOpt[String], (body \ "redirectUri").asOpt[String]))
    }
}
