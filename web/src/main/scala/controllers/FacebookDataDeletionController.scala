package controllers

import java.util.Locale

import play.api.Logging
import play.api.libs.json.Json
import play.api.mvc.*
import models.UserId
import services.auth.{FacebookSignedRequest, FacebookUserId}
import services.users.{AccountDeletion, UserLookup}

/**
 * Facebook's "Data Deletion Request Callback" (Meta app dashboard →
 * Facebook Login → Settings → User Data Deletion).
 *
 * When a user removes our app from their Facebook account, Facebook
 * POSTs a `signed_request` to `POST /facebook/data-deletion`. We verify
 * it against the app secret, look up the local user by their Facebook
 * id (`provider=facebook`, `providerSub=<user_id>`), delete their row +
 * state, and return the JSON receipt Meta requires:
 *
 *   { "url": "<status page>", "confirmation_code": "<code>" }
 *
 * `GET /facebook/data-deletion/status` renders that human-readable
 * status page. Deletion is synchronous and already complete by the time
 * we respond, so the page is a static confirmation keyed by the echoed
 * code — we deliberately keep no record to look up (we just deleted
 * everything we held for that user).
 *
 * Wired only when `FACEBOOK_APP_SECRET` is set; absent it, the callback
 * returns 503 so a misconfigured deploy fails loudly rather than
 * silently accepting requests it cannot verify.
 */
class FacebookDataDeletionController(
  cc:              ControllerComponents,
  // The deployment's country: its brand on the pages, and their language when the link names none.
  country:         models.Country,
  appSecret:       Option[settings.FacebookAppSecret],
  userLookup:            UserLookup,
  accountDeletion: AccountDeletion,
  urls: SiteUrls
) extends AbstractController(cc) with Logging {

  private given SiteUrls = urls

  def callback(): Action[AnyContent] = Action { request =>
    (for
      secret <- configuredSecret
      signed <- signedRequestOf(request)
      parsed <- verified(signed, secret)
      _      <- deleteAccountOf(parsed.userId)
    yield receipt(request, parsed.userId)).merge
  }

  private def configuredSecret: Either[Result, String] =
    appSecret.map(_.value).toRight {
      logger.error("Facebook data-deletion callback hit but FACEBOOK_APP_SECRET is unset")
      ServiceUnavailable(Json.obj("error" -> "Facebook integration not configured"))
    }

  private def signedRequestOf(request: Request[AnyContent]): Either[Result, String] =
    request.body.asFormUrlEncoded.flatMap(_.get("signed_request")).flatMap(_.headOption).toRight {
      logger.warn("Facebook data-deletion callback missing signed_request")
      BadRequest(Json.obj("error" -> "missing signed_request"))
    }

  private def verified(signed: String, secret: String): Either[Result, FacebookSignedRequest] =
    FacebookSignedRequest.parse(signed, secret).left.map { reason =>
      logger.warn(s"Rejected Facebook data-deletion callback: $reason")
      BadRequest(Json.obj("error" -> reason))
    }

  /** The receipt confirms the deletion to Meta, so it goes out only once the
   *  account was found and deleted, or found absent. A lookup or a delete that
   *  FAILED is neither: answer 503 so Meta retries, instead of confirming a
   *  deletion that never ran. */
  private def deleteAccountOf(facebookUserId: FacebookUserId): Either[Result, Unit] = {
    val attempt = scala.util.Try(userLookup.findByProviderSub("facebook", facebookUserId.value).map { user => accountDeletion.delete(user.id); user.id })
    val outcome = FacebookDataDeletionController.outcomeOf(facebookUserId, attempt.toEither.left.map(_.getMessage))
    outcome.log(logger)
    outcome.answer
  }

  private def receipt(request: RequestHeader, facebookUserId: FacebookUserId): Result = {
    val statusUrl = ForwardedUrl.base(request) + urls.FacebookDataDeletionController.status(facebookUserId.value).url
    Ok(Json.obj("url" -> statusUrl, "confirmation_code" -> facebookUserId.value))
  }

  /** `GET /facebook/data-deletion` — the human-readable deletion instructions,
   *  served on the SAME path as the POST callback above.
   *
   *  Meta's dashboard has two data-deletion fields: a callback it POSTs a
   *  `signed_request` to, and an "instructions URL" it FETCHES and refuses to
   *  save unless it answers. A POST-only route gave a bare 404 to the second and
   *  to anyone pasting the URL into a browser, which reads as a broken deployment
   *  rather than as the wrong verb. Answering both verbs on one path means either
   *  field can take the same URL.
   *
   *  Unlike [[callback]] this does NOT depend on `FACEBOOK_APP_SECRET`: it
   *  discloses nothing and Meta fetches it while reviewing an app that may not be
   *  fully configured yet, so a 503 here would block the review it exists for.
   *
   *  Language comes from the LINK (`?lang=`) with the deployment's own as the
   *  fallback, exactly as [[LegalController.privacy]] does — the reviewer reading
   *  it is rarely in the country whose deployment answers. */
  def instructions(lang: Option[String]): Action[AnyContent] = Action {
    val language = lang.map(_.trim.toLowerCase(Locale.ROOT))
      .filter(_.nonEmpty)
      .getOrElse(country.language.getLanguage)
    Ok(if language == "pl" then views.html.facebookDataDeletionInstructions(country)
       else views.html.facebookDataDeletionInstructionsEn(country))
  }

  def status(code: String): Action[AnyContent] = Action {
    if country.language.getLanguage == "pl" then Ok(views.html.facebookDataDeletion(country, code))
    else Ok(views.html.facebookDataDeletionEn(country, code))
  }
}

object FacebookDataDeletionController {
  /** What a deletion attempt came to, and what the callback answers for it. */
  private[controllers] enum Outcome {
    case Failed(facebookUserId: FacebookUserId, message: String)
    case Removed(facebookUserId: FacebookUserId, accountId: UserId)
    case NoAccount(facebookUserId: FacebookUserId)

    def answer: Either[Result, Unit] = this match {
      case Failed(_, _) => Left(Results.ServiceUnavailable(Json.obj("error" -> "account store unavailable, retry later")))
      case _            => Right(())
    }

    def log(logger: play.api.Logger): Unit = this match {
      case Failed(fb, message)  => logger.error(s"Facebook data-deletion: deleting the account of fb $fb failed: $message")
      case Removed(fb, account) => logger.info(s"Facebook data-deletion: removed account $account (fb $fb)")
      case NoAccount(fb)        => logger.info(s"Facebook data-deletion: no local account for fb $fb — nothing to delete")
    }
  }

  private[controllers] def outcomeOf(facebookUserId: FacebookUserId, attempt: Either[String, Option[UserId]]): Outcome = attempt match {
    case Left(message)         => Outcome.Failed(facebookUserId, message)
    case Right(Some(account))  => Outcome.Removed(facebookUserId, account)
    case Right(None)           => Outcome.NoAccount(facebookUserId)
  }
}
