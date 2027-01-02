package modules.webwiring

import controllers.{AccountController, FacebookDataDeletionController, UserStateController}
import services.UptimeSampling
import services.auth.{AuthExchangeCodeStore, AuthExchangeCodes, InMemoryAuthExchangeCodeStore, MongoAuthExchangeCodeStore}
import services.facebook.{FacebookUsageBrake, FacebookUsageReporting, MongoFacebookSlots}
import services.users.{AccountDeletion, MongoUserRepository, MongoUserStateRepository, UserRepository, UserStateRepository}
import tools.{HttpFetch, HttpTelemetry, RealHttpFetch, TlsTrust}

/** ── Accounts ──────────────────────────────────────────────────────────────
 *  The signed-in visitor: the users + user-state repositories on the shared
 *  users database, the one-shot exchange codes kept there that carry a sign-in
 *  across a domain hop, the outbound fetches, and the account controllers. How a
 *  visitor signs in is [[AuthWiring]]'s. */
trait UsersWiring { self: Wiring =>

  // OAuth providers + token validators make outbound HTTP; the uptime
  // telemetry records their latency on the same /uptime surface the worker feeds.
  lazy val httpFetch: HttpFetch = new HttpTelemetry(new RealHttpFetch(), new UptimeSampling(uptimeMonitor, stopwatch))

  // Facebook's sign-in calls spend the app's hourly allowance the worker's re-scrapes pace on, so
  // each reports Facebook's usage reading to the fleet's brake on them (the fleet database's
  // re-scrape quota). Without the fleet database, the plain fetch: nothing to hold.
  lazy val facebookHttpFetch: HttpFetch = fleetConnection.database.fold(httpFetch)(db =>
    new HttpTelemetry(new FacebookUsageReporting(new RealHttpFetch(tls = TlsTrust.newContext()), new FacebookUsageBrake(
      new MongoFacebookSlots(db.getCollection(MongoFacebookSlots.Collection)), clock)), new UptimeSampling(uptimeMonitor, stopwatch)))

  // The SHARED users database, read by every pod directly — nothing between it
  // and the controllers. One person is served by several processes at once:
  // each country is its own pod (and the showtimes.cc ones share the session
  // cookie), the apex pod answers `/auth/…` for all of them, and a rolling
  // deploy runs two of one country side by side. A per-process copy of a row
  // is invisible to every other pod's writes, and both rows here are ones those
  // writes change: `sessionVersion` (a logout's revoked cookie kept working on every
  // other pod for the copy's hour, and signed the asking device out of them),
  // and the hidden-films sets (a pod wrote back the row as IT last saw it,
  // erasing another country's hide, and answered reads with the old set for ten
  // minutes). Both reads are one `_id`/`userId` lookup against the fleet's own
  // replica set, made only for signed-in visitors. `UserAcrossPodsSpec` pins
  // these sequences.
  lazy val userRepository:      UserRepository      = new MongoUserRepository(usersConnection.database)
  // Started here, at boot: a country nobody signs in to never reads or writes the store, and opening it is what
  // publishes its write-error series (AppMetricAbsent reads an absent family as unwired).
  lazy val userStateRepository: UserStateRepository = {
    val store = new MongoUserStateRepository(usersConnection.database,
      writeOutcomes = userStateWriteMetrics, indexHealth = userStateIndexMetrics)
    store.start()
    store
  }

  // One-shot sign-in codes for the two handoffs a session cookie cannot make:
  // the native apps' `kinowo://` deep link, and the country switch across the
  // kinowo.net / showtimes.cc domain boundary. They live in the SHARED users
  // database because the cross-domain hop mints on one pod and redeems on
  // ANOTHER — an in-process cache is exactly as unreachable there as the cookie
  // it stands in for. With no Mongo at all (local dev) the in-process store
  // keeps the native-app handoff working, since that one does start and finish
  // on the same pod.
  lazy val authExchangeCodes: AuthExchangeCodes = new AuthExchangeCodes(
    usersConnection.database.fold[AuthExchangeCodeStore](new InMemoryAuthExchangeCodeStore(clock))(
      database => new MongoAuthExchangeCodeStore(Some(database))), clock)

  lazy val accountDeletion: AccountDeletion = new AccountDeletion(userRepository, userStateRepository)
  lazy val userStateController = new UserStateController(controllerComponents, userStateRepository, userRepository, clock)
  lazy val accountController = new AccountController(controllerComponents, accountDeletion, userRepository)
  lazy val facebookDataDeletionController =
    new FacebookDataDeletionController(controllerComponents, country, processConfiguration.facebookAppSecret, userRepository, accountDeletion, urls = siteUrls)

  /** The controllers the router serves the account and per-user routes with ([[modules.AppComponents.router]]). */
  lazy val usersRouted = (userStateController, accountController, facebookDataDeletionController)
}
