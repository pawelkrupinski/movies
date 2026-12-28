package services

/** What an absent or unreachable Mongo means for a [[MongoConnection]] — the opening root's policy (a test, a local
 *  opt-out), not a setting of the connection: `Required` refuses a
 *  misconfigured boot and reconnects an unreachable one in the background; `Optional`
 *  disables the connection and degrades (repositories no-op, pages render film-less); `Wanted` never refuses a
 *  boot, disabling a misconfigured connection like `Optional`, but reconnects an unreachable one like `Required`
 *  (and, reconnected, asks for the restart that rebinds what was wired without it) — a database the process can
 *  run without but should not lose to one slow probe at boot (the worker's fleet database). */
enum MongoRequirement derives CanEqual {
  case Required, Optional, Wanted
}

object MongoRequirement {

  /** [[of]] for a deployed process (not a test): required unless it opted out. */
  def deployed(optedOut: settings.MongoOptional): MongoRequirement = of(settings.ApplicationMode.Production, optedOut)

  /** Pure policy core for the boot-failure decision: Mongo is required
   *  everywhere except tests, unless a local dev opted out (e.g. via
   *  `MONGODB_OPTIONAL`). Takes the settings' own mode — no Play `Mode`, no env reads —
   *  so the services layer doesn't depend on the framework and the rule
   *  stays trivially unit-testable. */
  def of(mode: settings.ApplicationMode, optedOut: settings.MongoOptional): MongoRequirement =
    if mode != settings.ApplicationMode.Test && !optedOut.value then Required else Optional
}
