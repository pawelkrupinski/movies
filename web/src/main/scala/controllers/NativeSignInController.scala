package controllers

import scala.util.{Failure, Success, Try}

import models.User
import play.api.Logging
import play.api.libs.functional.syntax.*
import play.api.libs.json.{JsValue, Json, Reads}
import play.api.mvc.*
import services.auth.{AuthExchangeCodes, NativeTokenVerifier, OauthAccounts}
import services.users.UserRepository
import tools.WireReads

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
    val rejected = Unauthorized(Json.obj("error" -> SignInFlow.TokenRejected))
    Try(nativeTokens.profile(request.provider, request.token, request.fullName, request.redirectUri)) match {
      case Failure(e) =>
        logger.warn(s"Token validation failed for ${request.provider}: ${e.getMessage}", e)
        rejected
      case Success(Left(refusal)) =>
        logger.warn(s"Token validation failed for ${request.provider}: ${refusal.message}")
        rejected
      case Success(Right(profile)) =>
        SignInFlow.signIn(accounts, request.provider, profile, clock.instant(), failed = InternalServerError(Json.obj("error" -> "Couldn't complete sign-in.")))(SignInFlow.signedInJson)
    }
  }

  def exchange(): Action[JsValue] = Action(parse.json) { request => PerUserResponse(redeemExchangeCode(request.body)) }

  private def redeemExchangeCode(body: JsValue): Result = {
    val exchange = body.as[NativeSignInController.ExchangeBody]
    val user = for {
      userId <- exchange.code.flatMap(exchangeCodes.redeem(_, verifier = exchange.verifier))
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
  def tokenRequest(body: JsValue): Either[Result, TokenRequest] = {
    val wire = body.as[TokenBody]
    (wire.provider, wire.token) match {
      case (None, _) => Left(Results.BadRequest(Json.obj("error" -> "missing provider")))
      case (_, None) => Left(Results.BadRequest(Json.obj("error" -> "missing token")))
      case (Some(provider), Some(token)) =>
        Right(TokenRequest(provider, token, wire.fullName, wire.redirectUri))
    }
  }

  /** The wire body of `POST /auth/token`; a field absent or not a string reads as none, and the two required ones then 400. */
  final case class TokenBody(provider: Option[String], token: Option[String], fullName: Option[String], redirectUri: Option[String])

  /** The wire body of `POST /auth/exchange`: the one-shot code and the PKCE verifier that goes with a challenged one. */
  final case class ExchangeBody(code: Option[String], verifier: Option[String])

  given Reads[TokenBody] = (WireReads.lenient[String]("provider") and WireReads.lenient[String]("token") and
    WireReads.lenient[String]("fullName") and WireReads.lenient[String]("redirectUri"))(TokenBody.apply)
  given Reads[ExchangeBody] = (WireReads.lenient[String]("code") and WireReads.lenient[String]("verifier"))(ExchangeBody.apply)
}
