package services.auth

/** Who a native app's provider token says is signing in (`POST /auth/token`): a thin dispatch over the
 *  per-provider table the composition root builds ([[NativeSignIn]]), which holds every check. A provider not in
 *  the table is refused like a refused token. */
final class NativeTokenVerifier(signIns: Map[String, NativeSignIn]) {

  def profile(provider: String, token: String, fullName: Option[String], redirectUri: Option[String]): Either[SignInRefusal, OauthProfile] =
    signIns.get(provider).toRight(SignInRefusal(s"Unknown provider: $provider")).flatMap(_.profile(token, fullName, redirectUri))
}

object NativeTokenVerifier {
  /** No token validator: only a code one of `providers` exchanges (a `redirectUri` sign-in) names anybody. */
  def codeExchangeOnly(providers: Map[String, OauthProvider]): NativeTokenVerifier =
    new NativeTokenVerifier(Seq("google" -> "Google", "facebook" -> "Facebook").map { case (name, label) =>
      name -> NativeSignIn(label, token = None, code = providers.get(name), codeExchange = CodeExchange.OnRedirect)
    }.toMap + ("apple" -> NativeSignIn("Apple", token = None, code = None, codeExchange = CodeExchange.Never)))

  /** Nothing configured: every native sign-in refused. */
  val Unconfigured: NativeTokenVerifier = codeExchangeOnly(Map.empty)
}
