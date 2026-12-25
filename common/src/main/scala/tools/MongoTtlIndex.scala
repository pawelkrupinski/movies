package tools

import java.util.concurrent.TimeUnit

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try}

import com.mongodb.client.model.IndexOptions as JIndexOptions
import org.mongodb.scala.model.Indexes
import org.mongodb.scala.{Document, MongoCollection, ObservableFuture, SingleObservableFuture}
import play.api.Logging
import scala.util.control.NonFatal

/** Bring a single-field TTL index in line with a wanted `expireAfterSeconds`, by
 *  READING IT BACK FIRST and then REBUILDING it if it disagrees.
 *
 *  `createIndex` can create a TTL index but never ALTER one. The obvious way to
 *  change an existing expiry is `collMod` — and this fleet cannot use it. The
 *  callers used to fire it unconditionally on every construction and swallow the
 *  result at `logger.debug`, which hid two things at once:
 *
 *  1. The app's Mongo user holds `readWrite` on the country databases, and `readWrite`
 *     DOES NOT INCLUDE `collMod`. Every one of those commands came back
 *     `Unauthorized` (13), so the reconciliation the comments described has
 *     never once run in production, and nothing said so because `debug` is not
 *     enabled there. Measured 2026-09-05: ~30 rejected `collMod`s per pod boot,
 *     ~300 across a ten-pod rollout, each counted by mongod as a USER ASSERT —
 *     enough to help trip `MongodUserAssertionsRising` on a five-worker
 *     `Recreate` rollout.
 *  2. AND IT WAS HIDING A REAL DRIFT. The `uptimeBuckets` and `resolve_*` indexes
 *     did all happen to carry the wanted expiry, which made the dead mechanism look
 *     harmless. `detailCache-cinema-city` did not: read on 2026-09-06 it was still
 *     reaping at 6h in all five countries although `5096417e3` had set it to 2h the
 *     day before — and that commit existed because 6h against a 6h
 *     `Freshness.ttlFor(DetailEnrich)` window made half the scheduled refreshes
 *     answer from the cache's own copy and stamp `lastFetchedAt = now`, a refresh
 *     that cannot observe a change recorded as though it had. It took a read-back
 *     to notice; it was fixed by hand, and this class is why the reconciliation now
 *     has to work rather than merely be attempted.
 *
 *  `listIndexes`, `dropIndex` and `createIndex` ARE all covered by `readWrite`
 *  (asked of the server directly, not assumed). So the order turns around: read the
 *  expiry, and when it disagrees REBUILD the index rather than editing it — the one
 *  reconciliation this credential can actually perform. In the steady state that is
 *  a single `listIndexes` and nothing else.
 *
 *  Every step is a `Try`: a collection whose TTL cannot be reconciled must not
 *  stop the monitor or the resolution store from running. */
object MongoTtlIndex extends Logging {
  private val IndexTimeout = 10.seconds

  /** Ensure `collection` carries a TTL index on `field` expiring after
   *  `wantedSeconds` — creating it when absent, reconciling it when it
   *  disagrees, and doing nothing at all when it already agrees.
   *
   *  `label` names the CALLER, not the collection: this logs the collection
   *  itself, so passing a collection name here reads `resolve_tmdb: resolve_tmdb
   *  TTL index on ...`. */
  def reconcile(
    collection:    MongoCollection[Document],
    field:         String,
    wantedSeconds: Long,
    label:         String,
    mismatches:    TtlIndexMismatches
  ): Unit = {
    val name = collection.namespace.getCollectionName
    // THE KEY IS THE NAMESPACE, NOT THE COLLECTION NAME. A worker JVM builds one wiring per
    // country in `KINOWO_COUNTRIES`, and every country has its own `uptimeBuckets`,
    // `resolve_*` and `detail_cache` in its own database. Keyed by the bare name, Germany
    // reconciling its `uptimeBuckets` would clear the entry Poland recorded for a broken one
    // of the same name — the gauge would fall to zero and the alert clear itself while the
    // index was still wrong. That is the exact false negative this metric exists to prevent.
    val key = collection.namespace.getFullName
    TtlIndexDecision.decide(currentIndex(collection, field), wantedSeconds) match {
      // A read that FAILED says nothing about the index. Taken as "none", it went on to a
      // create the existing index then rejected, and RECORDED a mismatch — an alert about an
      // index that may well be right. Leave the gauge as it is; the next boot looks again.
      case TtlIndexDecision.Unreadable(exception) =>
        warnUnreadable(label, name, field, exception)

      case TtlIndexDecision.Agrees =>
        mismatches.resolved(key)

      case TtlIndexDecision.Disagrees(index, actual) =>
        logger.warn(s"$label: $name TTL index on `$field` expires after ${actual}s, want ${wantedSeconds}s — rebuilding it.")
        rebuild(collection, field, index, wantedSeconds, label, mismatches)

      case TtlIndexDecision.Absent =>
        val _ = create(collection, field, wantedSeconds).map { _ =>
          // SYMMETRY, so a namespace cannot stay counted after it is healthy again. Every
          // branch that ends with the index correct clears the entry; every branch that ends
          // with it wrong records one. There is no path to this today — `reconcile` runs once
          // per namespace per process, so nothing recorded a mismatch earlier in this JVM for
          // the clear to matter — which is why no case reaches it and none is invented. It is
          // here so the invariant holds if that ever stops being true.
          mismatches.resolved(key)
        }.recover { case NonFatal(exception) =>
          // The read said there is no index, so a create that fails is a real failure: the
          // collection goes unreaped (or a concurrent writer's index conflicts with ours).
          logger.error(s"$label: $name has no TTL index on `$field` and one could not be created: ${exception.getMessage}")
          mismatches.record(key)
        }
    }
  }

  /** For a process that SHARES the collection but does not own its schema: create the
   *  index when it is absent, and otherwise only SAY that it disagrees.
   *
   *  `uptimeBuckets` is written by both tiers — the worker records scrape outcomes, the
   *  serving app flushes its own buckets — and both authenticate as the app's Mongo user, so the
   *  read tier is perfectly able to drop an index the worker depends on. It should not be:
   *  a drop that succeeds and a create that fails is an unreaped collection either way, and
   *  a reader has no business being the one to cause it. Nor is there anything to gain,
   *  since both tiers compute the wanted expiry from the SAME constant — if the read tier
   *  sees a disagreement, the owner sees it too, rebuilds it, and reports it if it cannot.
   *
   *  So this warns and stops. It deliberately does NOT record a mismatch: the gauge means
   *  "the owner could not fix this", and a second process reporting the same index would
   *  double-count a problem it is not responsible for. */
  def ensure(
    collection:    MongoCollection[Document],
    field:         String,
    wantedSeconds: Long,
    label:         String
  ): Unit = {
    val name = collection.namespace.getCollectionName
    TtlIndexDecision.decide(currentIndex(collection, field), wantedSeconds) match {
      case TtlIndexDecision.Unreadable(exception) =>
        warnUnreadable(label, name, field, exception)
      case TtlIndexDecision.Agrees => ()
      case TtlIndexDecision.Disagrees(_, actual) =>
        logger.warn(s"$label: $name TTL index on `$field` expires after ${actual}s, want ${wantedSeconds}s — " +
          "leaving it to the process that owns this collection, which rebuilds it and reports if it cannot.")
      case TtlIndexDecision.Absent =>
        val _ = create(collection, field, wantedSeconds).recover { case NonFatal(exception) =>
          // Not this process's to fix either, so it is a note rather than a mismatch: on a
          // cold collection the owner creates the index on its own next construction (and its own
          // failure to, `reconcile`'s ERROR and mismatch gauge, is where someone must act).
          logger.warn(s"$label: $name TTL index on `$field` could not be created here: ${exception.getMessage}")
        }
      ()
    }
  }

  private def warnUnreadable(label: String, name: String, field: String, exception: Throwable): Unit =
    logger.warn(s"$label: $name TTL index on `$field` could not be read, so it is left as it is: ${exception.getMessage}")

  /** Build the TTL index, reporting nothing: the two callers read a failure differently and
   *  each says so itself. Shared because they differ only in what they do when an index is
   *  already there and disagrees. */
  private def create(collection: MongoCollection[Document], field: String, wantedSeconds: Long): Try[Unit] =
    Try {
      val _ = Await.result(collection.createIndex(
        Indexes.ascending(field),
        new JIndexOptions().expireAfter(wantedSeconds, TimeUnit.SECONDS)
      ).toFuture(), IndexTimeout)
    }

  /** The existing single-field TTL index on `field`: its name and `expireAfterSeconds`. None when
   *  there is no such index, and a Failure when the indexes could not be read. */
  private def currentIndex(collection: MongoCollection[Document], field: String): Try[Option[(String, Long)]] =
    Try(TtlIndexDecision.ttlIndexOn(Await.result(collection.listIndexes().toFuture(), IndexTimeout), field))

  /** The `expireAfterSeconds` of [[currentIndex]]. */
  private def currentExpiry(collection: MongoCollection[Document], field: String): Try[Option[Long]] =
    currentIndex(collection, field).map(_.map(_._2))

  /** DROP AND RECREATE, because `collMod` is the one operation `readWrite` does not
   *  carry. Asked directly (`db.getRole("readWrite", {showPrivileges: true})` on
   *  mongo-1), the role grants `listIndexes`, `createIndex` and `dropIndex` and NOT
   *  `collMod` — so the in-place edit is unavailable to the app's Mongo user and the rebuild
   *  is the only reconciliation it can perform itself. That matters more than the
   *  elegance of the in-place edit: the alternative was a hand-granted role per
   *  country, and this repository has already shipped a country whose grant was
   *  forgotten (see `mongo-ci-read.nix`). Nothing has to be granted for a sixth
   *  country here.
   *
   *  THE WINDOW IS REAL AND SMALL. Between the drop and the create nothing reaps
   *  this collection. These are caches and rolling metric buckets, the largest of
   *  them ~6k documents per country, so the rebuild is milliseconds and a few
   *  unreaped seconds cost nothing.
   *
   *  THE FAILURE THAT MATTERS IS A DROP THAT SUCCEEDS AND A CREATE THAT DOES NOT —
   *  the collection is then left with NO TTL index and grows without bound. So the
   *  expiry is READ BACK AGAIN afterwards and a disagreement is recorded in
   *  [[TtlIndexMismatches]] for `TtlIndexMetrics` to publish, because this is exactly the
   *  class of failure that spent months invisible in a `logger.debug`. */
  private def rebuild(collection: MongoCollection[Document], field: String, index: String, wantedSeconds: Long,
                      label: String, mismatches: TtlIndexMismatches): Unit = {
    val name = collection.namespace.getCollectionName
    val key  = collection.namespace.getFullName
    // By the name read: the read accepts any single-field index on `field`, and one whose key spec
    // is not the ascending one (descending, say) is "not found" when dropped by that spec.
    Try(Await.result(collection.dropIndex(index).toFuture(), IndexTimeout)).flatMap(_ => create(collection, field, wantedSeconds)) match {
      case Failure(exception) =>
        logger.error(s"$label: $name TTL index on `$field` could not be rebuilt to ${wantedSeconds}s: ${exception.getMessage}")
        mismatches.record(key)
      case Success(_) =>
        TtlIndexDecision.readBackMismatch(currentExpiry(collection, field), wantedSeconds) match {
          case None =>
            logger.info(s"$label: $name TTL index on `$field` now expires after ${wantedSeconds}s.")
            mismatches.resolved(key)
          case Some(readBack) =>
            logger.error(s"$label: $name TTL index on `$field` reads back as $readBack " +
              s"after a rebuild to ${wantedSeconds}s — the collection may now have NO TTL index and will grow.")
            mismatches.record(key)
        }
    }
  }
}
