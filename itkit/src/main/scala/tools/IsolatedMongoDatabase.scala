package tools

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicBoolean

import scala.concurrent.Await
import scala.util.control.NonFatal

import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.{MongoClient, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}

/**
 * A throwaway database with a name nobody else can be using, for specs that need
 * a REAL Mongo but must not see — or be seen by — anything running beside them.
 *
 * The `it/` layer's existing convention is one shared database plus per-document
 * sentinel ids and an `afterAll` purge, which works only because those specs
 * touch a handful of known rows. A spec that writes a whole country's corpus and
 * then reads the collection back WHOLE cannot use it: a co-running spec's rows
 * would be indistinguishable from its own, and `IntegrationTest / parallelExecution`
 * is `true`. Isolating by DATABASE rather than by document keeps the legs
 * genuinely independent — including three country legs of the same spec.
 *
 * The name carries the purpose, the discriminator, and enough entropy to survive
 * two runs starting in the same millisecond, so a leaked database is traceable to
 * whatever left it behind.
 */
final class IsolatedMongoDatabase private (val client: MongoClient, val database: MongoDatabase) extends AutoCloseable {

  private val dropped = new AtomicBoolean(false)
  private val finished = new CountDownLatch(1) // a second caller waits for the first's drop, as the monitor made it

  /**
   * Drop this database and close its client. Safe to call twice.
   *
   * The handle owns exactly one database, so a suite tidying up can only ever drop its
   * own: an earlier process-wide registry offered a drop-everything call, and a suite that
   * finished first took another suite's database out from under it — the victim failed
   * only when run alongside the other, the least diagnosable way to fail.
   */
  def drop(): Unit =
    if dropped.compareAndSet(false, true) then {
      try Await.result(database.drop().toFuture(), SpecTimeouts.Io)
      catch { case NonFatal(_) => () }   // a suite that failed early must still close its client
      finally { client.close(); finished.countDown() }
    } else finished.await()

  override def close(): Unit = drop()

  /**
   * Drop the database until it STAYS dropped, then close the handle: a daemon thread of the code under test (a monitor's
   * init) can recreate the database after one drop. Never throws, so a cleanup cannot replace the suite's own result;
   * false when the database could not be confirmed gone, for the suite to say so.
   */
  def dropConfirmed(): Boolean = {
    val gone = Eventually.poll(pollMs = 250) {
      scala.util.Try {
        Await.result(database.drop().toFuture(), SpecTimeouts.Io)
        Await.result(database.listCollectionNames().toFuture(), SpecTimeouts.Io).isEmpty
      }.toEither.fold(_ => false, identity)
    }
    drop()
    gone
  }

  /**
   * An empty, EXISTING collection `name` in this database: any earlier one dropped, the new one
   * created, both under the spec's own bound ([[SpecTimeouts.Io]]) before the code under test is
   * handed it.
   *
   * Why created here, not on the store's first write: a write to a collection that does not exist
   * creates it (and, on a first collection, the database) inside that write — catalog entries, new
   * WiredTiger tables, a majority wait — and on a loaded runner's shared mongod that is the one
   * slow step, run under the STORE's production bound (10 s for most). On 2026-11-22 the landing
   * check of an unrelated tools change failed on FacebookRescrapeStoreContractSpec's first Mongo
   * case alone: `add`'s 10 s Future timed out on the upsert that created the suite's first
   * collection, while the cases after it, each writing a collection of its own, passed. Setup is
   * the spec's wait; the store's bound then times only what the contract is about.
   */
  def freshCollection(name: String): MongoCollection[Document] = {
    Await.result(database.getCollection(name).drop().toFuture(), SpecTimeouts.Io)
    Await.result(database.createCollection(name).toFuture(), SpecTimeouts.Io)
    database.getCollection[Document](name)
  }
}

object IsolatedMongoDatabase {

  /** Prefix every isolated database shares. A killed run's strays are reclaimed by
   *  [[RunScopedDatabaseName.sweepOrphans]], which every open runs first. */
  val Prefix: String = "kinowo_isolated"

  /** A uniquely-named database that outlives a single block — for a suite whose
   *  tests SHARE one expensive fixture and so cannot each wrap their own scope.
   *  The suite owns the handle and must [[IsolatedMongoDatabase.drop]] it when it
   *  ends; until then the database is left in place deliberately.
   *
   *  Prefer [[withDatabase]] whenever the work fits inside one block: it cannot
   *  leak, because the drop is in a `finally`. */
  def open(target: IntegrationMongoTarget, purpose: String): IsolatedMongoDatabase = {
    target.requireThrowaway()
    val client = MongoClient(target.uri.value)
    val _ = RunScopedDatabaseName.sweepOrphans(client, target.uri)
    new IsolatedMongoDatabase(client, client.getDatabase(nameFor(purpose)))
  }

  /** Open a uniquely-named database on `uri`, run `body` against it, and drop it
   *  afterwards — dropped even when `body` throws, since the alternative is an
   *  orphan database per failed run. */
  def withDatabase[A](target: IntegrationMongoTarget, purpose: String)(body: MongoDatabase => A): A = {
    target.requireThrowaway()
    val client = MongoClient(target.uri.value)
    val name   = nameFor(purpose)
    try {
      val _ = RunScopedDatabaseName.sweepOrphans(client, target.uri)
      val database = client.getDatabase(name)
      try body(database)
      finally Await.result(database.drop().toFuture(), SpecTimeouts.Io)
    } finally client.close()
  }

  /** Mongo rejects a database name over 63 characters, and the run-scoped suffix is
   *  ~30 of them — so a caller's `purpose` is TRUNCATED to what is left rather than
   *  allowed to overflow. A too-long purpose used to surface as `InvalidNamespace`
   *  from deep inside a lazy wiring init, which reads as the storage being broken
   *  rather than the name being long. */
  private val MaxDatabaseNameLength = 63

  /**
   * `kinowo_isolated_<purpose>_pid<pid>_<nanos>` ([[RunScopedDatabaseName]]) — lower-cased and stripped of anything
   * Mongo won't accept in a database name.
   *
   * PRIVATE, because it is not idempotent: the `<nanos>` means every call returns a
   * different name. A caller that generated one here to label a database it had already
   * opened got a SECOND, unrelated database — repositories wrote to one while a
   * connection resolved collections in the other, and the corpus vanished between them
   * with nothing in error. Take the name from the opened `MongoDatabase` instead; it
   * carries its own.
   */
  private def nameFor(purpose: String): String = {
    val safe = purpose.toLowerCase(java.util.Locale.ROOT).replaceAll("[^a-z0-9]+", "_").stripPrefix("_").stripSuffix("_")
    val suffix = RunScopedDatabaseName.freshSuffix()
    val room   = MaxDatabaseNameLength - Prefix.length - 1 - suffix.length
    s"${Prefix}_${safe.take(math.max(1, room))}$suffix"
  }
}
