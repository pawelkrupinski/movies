package services.auth

import java.time.Instant
import java.util.Locale

import models.{User, UserId}
import services.users.UserRepository

/** The account a provider's profile signs in as: keyed by the lower-cased email,
 *  created on first sign-in, refreshed (provider, its `sub`, name, avatar, last
 *  seen) on every later one. */
final class OauthAccounts(userRepository: UserRepository) {

  /** The stored row for `profile` — its `sessionVersion` may be a revoke's that
   *  landed after the read here, and it is what the new cookie must carry. Throws
   *  when the profile carries no email: there is nothing to identify the user by. `now` is the sign-in's
   *  instant, read once by the caller. */
  def signIn(provider: String, profile: OauthProfile, now: Instant): User = {
    val email = OauthAccounts.emailOf(provider, profile)
    userRepository.upsert(OauthAccounts.signedIn(userRepository.findById(UserId(email)), email, provider, profile, now))
  }
}

object OauthAccounts {
  /** The address that identifies `profile`'s user; throws for a profile with none. */
  private[auth] def emailOf(provider: String, profile: OauthProfile): String =
    profile.email.getOrElse(
      throw new RuntimeException(s"OAuth $provider profile has no email — cannot identify user")
    ).toLowerCase(Locale.ROOT)

  /** The row a sign-in at `now` stores: the existing one refreshed from the profile, or a new one. */
  private[auth] def signedIn(found: Option[User], email: String, provider: String, profile: OauthProfile, now: Instant): User =
    found match {
      case Some(existing) =>
        existing.copy(
          provider    = provider,
          providerSub = profile.sub,
          displayName = profile.displayName.orElse(existing.displayName),
          avatarUrl   = profile.avatarUrl.orElse(existing.avatarUrl),
          lastSeenAt  = now
        )
      case None =>
        User(
          id          = UserId(email),
          provider    = provider,
          providerSub = profile.sub,
          email       = Some(email),
          displayName = profile.displayName,
          avatarUrl   = profile.avatarUrl,
          createdAt   = now,
          lastSeenAt  = now
        )
    }
}
