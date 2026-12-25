package services.auth

/** Whether a native sign-in exchanges the web flow's authorization code when a `redirectUri` comes with the credential. */
enum CodeExchange derives CanEqual {
  case OnRedirect, Never
}

/** One provider's native sign-in, as the composition root wires it.
 *
 *  Apple always sends an identity token. Google and Facebook send either a token for their validator or, with a
 *  `redirectUri` (`codeExchange` is [[CodeExchange.OnRedirect]]), an authorization code the app's own flow obtained, exchanged through the same
 *  [[OauthProvider]] the web flow uses. A provider that is not configured is refused like a refused token.
 *
 *  @param token the provider's token check (token, the name the app sent): a validator's `validate`
 *  @param code  the web flow's provider, which exchanges a code */
final case class NativeSignIn(
  label:          String,
  token:          Option[(String, Option[String]) => Either[SignInRefusal, OauthProfile]],
  code:           Option[OauthProvider],
  codeExchange:   CodeExchange
) {

  def profile(credential: String, fullName: Option[String], redirectUri: Option[String]): Either[SignInRefusal, OauthProfile] =
    redirectUri.filter(_ => codeExchange == CodeExchange.OnRedirect).fold(
      configured(token).flatMap(_(credential, fullName)))(uri => configured(code).map(_.exchangeCode(credential, uri)))

  private def configured[A](part: Option[A]): Either[SignInRefusal, A] = part.toRight(SignInRefusal(s"$label not configured"))
}
