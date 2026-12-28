package tools

import settings.{DatabasePerJvm, HarnessConfiguration, MongoDatabaseName, MongoUri, ProcessConfiguration, RemoteIntegrationAllowed}

/**
 * The Mongo an integration run writes to: the throwaway cluster (`uri`), the database name
 * every suite's own database is prefixed with, and whether a credentialed (remote) cluster
 * was deliberately allowed ([[IntegrationMongo.OverrideVar]]).
 *
 * A value the spec — the root of its own run — resolves once from its configuration and
 * hands to the harness, so nothing in the harness reads the process for itself.
 */
final case class IntegrationMongoTarget(uri: MongoUri, databasePrefix: MongoDatabaseName, remoteAllowed: RemoteIntegrationAllowed) {

  /** Refuse a real cluster unless one was deliberately allowed — see [[IntegrationMongo]] — and a
   *  prefix another live run holds ([[IntegrationRunClaim]]). */
  def requireThrowaway(): Unit = {
    IntegrationMongo.requireThrowaway(uri.value, remoteAllowed.value)
    IntegrationRunClaim.claim(this)
  }
}

object IntegrationMongoTarget {

  /** `MONGODB_URI`, `MONGODB_DB` (default `kinowo`) and the override; None when no cluster is
   *  named. */
  def from(configuration: ProcessConfiguration): Option[IntegrationMongoTarget] = {
    val address = configuration.mongoAddress
    val harness = new HarnessConfiguration(configuration.env)
    address.uri.map(uri => IntegrationMongoTarget(uri,
      prefixFor(address.database.getOrElse(MongoDatabaseName("kinowo")), harness.databasePerJvm), harness.remoteIntegrationAllowed))
  }

  /** `base`, or (per JVM) `base_pid<pid>`: a mutation shard's runner JVMs are siblings, so none is another's ancestor and
   *  one shared prefix would make them rivals in [[IntegrationRunClaim]] and share the light specs' sentinel rows. */
  def prefixFor(base: MongoDatabaseName, perJvm: DatabasePerJvm): MongoDatabaseName =
    if perJvm.value then MongoDatabaseName(RunScopedDatabaseName.forThisRun(base.value)) else base
}
