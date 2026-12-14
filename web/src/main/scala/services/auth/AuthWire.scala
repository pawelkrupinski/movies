package services.auth

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shapes of the sign-in providers' answers and tokens, read apart from the domain. Every field is lenient as
 *  [[WireReads]] says (absent, null or mistyped reads as none): the readers that map them to an [[OauthProfile]] or a
 *  verdict still REFUSE a missing claim, exactly as the lookups they replaced did. */
private[auth] object AuthWire {

  /** A provider's token answer: the `access_token`, and the OAuth `error` code of a refusal. */
  final case class TokenAnswer(accessToken: Option[String], error: Option[String])
  /** Google's `userinfo` / `tokeninfo` answer: `tokeninfo` also names the `aud` the token was issued to. */
  final case class GoogleAnswer(sub: Option[String], email: Option[String], name: Option[String], picture: Option[String], aud: Option[String])
  /** Facebook's `/me` answer; its picture is the nested `picture.data.url`. */
  final case class FacebookProfile(id: Option[String], email: Option[String], name: Option[String], pictureUrl: Option[String])
  /** Facebook's `debug_token` answer: whether the token is valid (absent or mistyped reads as not valid) and the app it was issued to. */
  final case class FacebookDebug(isValid: Boolean, app: Option[String])
  /** The payload of a verified Facebook `signed_request`. */
  final case class SignedRequestPayload(algorithm: Option[String], user: Option[String], issuedAt: Option[Long])
  /** An Apple identity token's JOSE header. */
  final case class AppleHeader(kid: Option[String], alg: Option[String])
  /** An Apple identity token's claims. */
  final case class AppleClaims(iss: Option[String], aud: Option[String], exp: Option[Long], sub: Option[String], email: Option[String])
  /** One RSA signing key of Apple's `/auth/keys` answer. */
  final case class AppleKey(kid: Option[String], n: Option[String], e: Option[String])
  /** Apple's `/auth/keys` answer: its keys, a malformed one dropped on its own. */
  final case class AppleKeys(keys: Seq[AppleKey])

  given Reads[TokenAnswer] = (WireReads.lenient[String]("access_token") and WireReads.lenient[String]("error"))(TokenAnswer.apply)
  given Reads[GoogleAnswer] = (WireReads.lenient[String]("sub") and WireReads.lenient[String]("email") and
    WireReads.lenient[String]("name") and WireReads.lenient[String]("picture") and WireReads.lenient[String]("aud"))(GoogleAnswer.apply)
  given Reads[FacebookProfile] = (WireReads.lenient[String]("id") and WireReads.lenient[String]("email") and
    WireReads.lenient[String]("name") and WireReads.lenientAt[String](__ \ "picture" \ "data" \ "url"))(FacebookProfile.apply)
  given Reads[FacebookDebug] = (WireReads.lenientAt[Boolean](__ \ "data" \ "is_valid").map(_.getOrElse(false)) and
    WireReads.lenientAt[String](__ \ "data" \ "app_id"))(FacebookDebug.apply)
  given Reads[SignedRequestPayload] = (WireReads.lenient[String]("algorithm") and WireReads.lenient[String]("user_id") and
    WireReads.lenient[Long]("issued_at"))(SignedRequestPayload.apply)
  given Reads[AppleHeader] = (WireReads.lenient[String]("kid") and WireReads.lenient[String]("alg"))(AppleHeader.apply)
  given Reads[AppleClaims] = (WireReads.lenient[String]("iss") and WireReads.lenient[String]("aud") and
    WireReads.lenient[Long]("exp") and WireReads.lenient[String]("sub") and WireReads.lenient[String]("email"))(AppleClaims.apply)
  given Reads[AppleKey] = (WireReads.lenient[String]("kid") and WireReads.lenient[String]("n") and WireReads.lenient[String]("e"))(AppleKey.apply)
  given Reads[AppleKeys] = WireReads.lenientSeqAt[AppleKey](__ \ "keys").map(AppleKeys.apply)
}
