package services.auth

/** A person as Facebook names them to this app (its app-scoped user id): a data-deletion callback's subject, and the
 *  `providerSub` of a Facebook-signed-in [[models.User]] (CLAUDE.md, "Typed ids, not strings"). */
final case class FacebookUserId(value: String) extends AnyVal derives CanEqual {
  override def toString: String = value
}
