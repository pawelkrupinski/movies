package services.auth

/** Why a native sign-in credential was refused: a decision over what the provider answered (a bad shape, the wrong
 *  audience, an expired token, a provider not configured), as a value. A failure to reach the provider is not one: it
 *  stays the transport's exception. The message never carries a provider answer's content. */
final case class SignInRefusal(message: String) {
  /** The exception a caller bound to a throwing contract (the web flow's `exchangeCode`) raises for this refusal. */
  def exception: RuntimeException = new RuntimeException(message)
}
