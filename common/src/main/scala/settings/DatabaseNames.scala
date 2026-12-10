package settings

// The two database-name values of `ConfigurationValues`'s kind that `settings.UsersDatabase` names (`name`), kept in
// a file of their own: the identity model's rules version digests every source the resolver reaches, and it reaches
// `Country`. Declared beside every other setting's type, they put all of those in the digest, and each new setting
// anywhere re-resolved every worker's whole corpus (`IdentityRulesSources`).

/** `MONGODB_DB` — an explicit corpus database, overriding the country's own. Also the
 *  name every connection is opened with once resolved (see `MongoAddress.databaseFor`). */
opaque type MongoDatabaseName = String
object MongoDatabaseName { def apply(value: String): MongoDatabaseName = value; extension (x: MongoDatabaseName) def value: String = x; given CanEqual[MongoDatabaseName, MongoDatabaseName] = CanEqual.derived }
/** `MONGODB_USERS_DB` — the database holding the SHARED `users` + `userStates`. */
opaque type UsersDatabaseName = String
object UsersDatabaseName {
  def apply(value: String): UsersDatabaseName = value
  given CanEqual[UsersDatabaseName, UsersDatabaseName] = CanEqual.derived
  extension (x: UsersDatabaseName) {
    def value: String = x
    def database: MongoDatabaseName = MongoDatabaseName(x)
  }
}
