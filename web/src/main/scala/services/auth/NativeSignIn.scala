package services.auth

/** One provider's native sign-in, as the composition root wires it.
 *
 *  Apple always sends an identity token. Google and Facebook send either a token for their validator or, with a
 *  `redirectUri` (`codeOnRedirect`), an authorization code the app's own flow obtained, exchanged through the same
 *  [[OauthProvider]] the web flow uses. A provider that is not configured throws like a refused token.
 *
 *  @param token the provider's token check (token, the name the app sent): a validator's `validate`
 *  @param code  the web flow's provider, which exchanges a code */
final case class NativeSignIn(
  label:          String,
  token:          Option[(String, Option[String]) => OauthProfile],
  code:           Option[OauthProvider],
  codeOnRedirect: Boolean
) {

  def profile(credential: String, fullName: Option[String], redirectUri: Option[String]): OauthProfile =
    redirectUri.filter(_ => codeOnRedirect) match {
      case Some(uri) => configured(code).exchangeCode(credential, uri)
      case None      => configured(token)(credential, fullName)
    }

  private def configured[A](part: Option[A]): A = part.getOrElse(throw new RuntimeException(s"$label not configured"))
}
