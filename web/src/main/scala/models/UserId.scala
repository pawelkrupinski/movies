package models

/** A signed-in user (CLAUDE.md, "Typed ids, not strings"): the user's lowercased email ([[User.id]]), the session's
 *  `userId` claim and a `userStates` row's key. Stored as its raw string, converted at the session and the users'
 *  codecs ([[services.users.UserCodecs]]). */
final case class UserId(value: String) extends AnyVal derives CanEqual {
  override def toString: String = value
}
