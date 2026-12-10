package services.auth

/** A person as Facebook names them to this app (its app-scoped user id): a data-deletion callback's subject, and the
 *  `providerSub` of a Facebook-signed-in [[models.User]] (CLAUDE.md, "Typed ids, not strings"). */
opaque type FacebookUserId = String

object FacebookUserId {
  def apply(value: String): FacebookUserId = value
  extension (id: FacebookUserId) def value: String = id
  given CanEqual[FacebookUserId, FacebookUserId] = CanEqual.derived
}
