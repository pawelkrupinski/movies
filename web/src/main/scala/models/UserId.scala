package models

/** A signed-in user (CLAUDE.md, "Typed ids, not strings"): the user's lowercased email ([[User.id]]), the session's
 *  `userId` claim and a `userStates` row's key. An opaque String: a document's field holds it unchanged. */
opaque type UserId = String

object UserId {
  def apply(value: String): UserId = value
  extension (id: UserId) def value: String = id
  given CanEqual[UserId, UserId] = CanEqual.derived
}
