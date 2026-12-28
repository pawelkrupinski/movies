package tools

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

import com.mongodb.MongoCommandException
import org.bson.conversions.Bson
import org.bson.{BsonArray, BsonDocument}
import org.mongodb.scala.bson.collection.immutable.Document as ImmutableDocument
import org.mongodb.scala.model.IndexOptions
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import play.api.Logging

/** Ensure an index exists with the wanted options — and, when an earlier PLAIN index of
 *  the same keys is in the way of a wanted UNIQUE one, convert that index in place.
 *
 *  `createIndex` cannot alter an existing index. Asked for `unique` over a plain index of
 *  the same name it answers IndexKeySpecsConflict (86) — measured on 7.0 and the fleet's
 *  8.3, for a uniqueness change and a partial-filter change alike — and the callers used to
 *  handle only IndexOptionsConflict (85), log the 86 at WARN, and carry on WITHOUT the
 *  unique index: `movies.key` has been plain in all five country databases since it was
 *  made unique (096df7444), one WARN per boot.
 *
 *  NEVER DROP. Dropping and rebuilding leaves a window with no index at all, and when a
 *  duplicate exists the rebuild then fails and leaves the collection with NO index — the
 *  old 85 branch here did exactly that (and, since a modern mongod answers 85 only when the
 *  same spec already exists under ANOTHER name, it dropped an index that did not exist). The
 *  in-place conversion (MongoDB 6.0+) is two `collMod`s: `prepareUnique` makes the index
 *  refuse NEW duplicates, then `unique` converts it — and that second step fails cleanly
 *  with CannotConvertIndexToUnique (359), listing the violating documents, while the old
 *  index stays exactly as it was. Re-running either on an index that already has the flag
 *  is a no-op, so two pods booting together both succeed.
 *
 *  Anything other than "plain where unique is wanted" — a different partial filter, a
 *  different sparseness, unique where plain is wanted — cannot be converted in place and is
 *  reported at ERROR for an operator, with the old index left serving.
 *
 *  `collMod` is NOT in the `readWrite` role (see [[MongoTtlIndex]]), so a credential
 *  without it gets Unauthorized (13); that too is an ERROR naming the missing privilege,
 *  and the old index stays. */
object MongoIndex extends Logging {

  sealed trait Outcome { def inPlace: Boolean }
  object Outcome {
    /** Created, or already there with the wanted options. */
    case object Present extends Outcome { val inPlace = true }
    /** A plain index of the same keys was converted to unique in place. */
    case object ConvertedToUnique extends Outcome { val inPlace = true }
    /** The wanted index is not in place; whatever index was there is left untouched. */
    final case class NotInPlace(reason: String) extends Outcome { val inPlace = false }
  }

  private val IndexOptionsConflict       = 85
  private val IndexKeySpecsConflict      = 86
  private val Unauthorized               = 13
  private val CannotConvertIndexToUnique = 359
  private val Raced                      = Set(125 /* CommandFailed */, 72 /* InvalidOptions */)
  private val Gone                       = Set(26 /* NamespaceNotFound */, 27 /* IndexNotFound */)
  private val ConversionAttempts         = 5
  private[tools] val RaceBackoffMillis = 200L
  private val Timeout                    = 30.seconds

  /** The collection an [[ensure]] call works on and the call's own parts: who asked (`label`, named in its log lines) and the
   *  `pause` between two attempts of a raced conversion. */
  private final case class Target(database: MongoDatabase, collection: String, label: String, pause: Long => Unit) {
    def ns: String = s"${database.name}.$collection"
  }

  /** Ensure `collection` in `database` carries an index on `keys` with `options`.
   *  `label` names the caller in the log lines; `pause` (millis) is the wait between two attempts of a conversion another
   *  pod raced ([[retryRaced]]): the process's one sleep, [[Sleep]]. Never throws. */
  def ensure(database: MongoDatabase, collection: String, keys: Bson, options: IndexOptions, label: String,
             pause: Long => Unit): Outcome = {
    val target = Target(database, collection, label, pause)
    val ns     = target.ns
    Try(Await.result(database.getCollection[Document](collection).createIndex(keys, options).toFuture(), Timeout)) match {
      case Success(_) => Outcome.Present
      case Failure(conflict: MongoCommandException)
          if conflict.getErrorCode == IndexKeySpecsConflict || conflict.getErrorCode == IndexOptionsConflict =>
        reconcile(target, keys.toBsonDocument, options)
      case Failure(exception) =>
        logger.error(s"$label: index on $ns ${keys.toBsonDocument.toJson} could not be created: ${exception.getMessage}")
        Outcome.NotInPlace(exception.getMessage)
    }
  }

  /** `createIndex` refused the wanted index for one already there: find the index on the same keys (the one named as
   *  wanted, else the first) and settle the wanted one against it. */
  private def reconcile(target: Target, keys: BsonDocument, options: IndexOptions): Outcome = {
    val Target(database, collection, label, _) = target
    val ns         = target.ns
    val wantedName = Option(options.getName).getOrElse(IndexSettlement.defaultName(keys))
    Try(Await.result(database.getCollection[Document](collection).listIndexes().toFuture(), Timeout).map(_.toBsonDocument)) match {
      case Failure(exception) =>
        logger.error(s"$label: index `$wantedName` on $ns conflicts with an existing one, which could not be read: ${exception.getMessage}")
        Outcome.NotInPlace(exception.getMessage)
      case Success(indexes) =>
        IndexSettlement.onSameKeys(indexes, keys, wantedName) match {
          case Some(existing) => settleAgainst(target, existing, wantedName, options)
          case None =>
            val reason = s"an index named `$wantedName` exists on other keys"
            logger.error(s"$label: cannot build `$wantedName` ${keys.toJson} on $ns — $reason; it is left as it is.")
            Outcome.NotInPlace(reason)
        }
    }
  }

  /** The wanted index against the `existing` one on its keys ([[IndexSettlement.settle]]): the same spec under another name is
   *  present (85), a plain one where unique is wanted is converted in place, and anything else is left serving for an operator. */
  private def settleAgainst(target: Target, existing: BsonDocument, wantedName: String, options: IndexOptions): Outcome =
    IndexSettlement.settle(existing, wantedName, options, target.ns, target.label) match {
      case IndexSettlement.Keep                 => Outcome.Present
      case IndexSettlement.Convert(index)       => convertToUnique(target, index)
      case IndexSettlement.Refuse(reason, line) => logger.error(line); Outcome.NotInPlace(reason)
    }

  /** Drop the index named `name` from `collection` when it is there — one a reordered or renamed
   *  successor superseded, which Mongo otherwise keeps maintaining on every write for nothing. Call
   *  it AFTER ensuring the successor, so the collection is never without one. An index or collection
   *  already gone is the done state, so every boot after the first, and two pods booting together,
   *  succeed quietly. Never throws: any other failure is a WARN and the index stays. */
  def dropSuperseded(collection: MongoCollection[Document], name: String, label: String): Unit = {
    val ns = collection.namespace.getFullName
    Try(Await.result(collection.dropIndex(name).toFuture(), Timeout)) match {
      case Success(_) => logger.info(s"$label: dropped the superseded index `$name` on $ns.")
      case Failure(gone: MongoCommandException) if Gone(gone.getErrorCode) => ()
      case Failure(exception) => logger.warn(s"$label: the superseded index `$name` on $ns could not be dropped: ${exception.getMessage}")
    }
  }

  /** Run `convert`, retrying a race with another pod. Two pods booting together race their
   *  `collMod`s on one index: mongod answers the loser with CommandFailed (125, "modified by another
   *  thread"), or with InvalidOptions (72) when the other pod's failed conversion cleared
   *  `prepareUnique` between this one's two steps. Both are retried after a growing `pause` (in
   *  millis) — back to back, all the attempts landed while the other pod was still mid-conversion;
   *  one the other pod already won (`alreadyWon`) is a success. */
  private[tools] def retryRaced(attempts: Int, pause: Long => Unit)(convert: () => Unit, alreadyWon: () => Boolean): Try[Unit] = {
    @scala.annotation.tailrec
    def attempt(number: Int): Try[Unit] =
      Try(convert()) match {
        case Failure(raced: MongoCommandException) if Raced(raced.getErrorCode) =>
          if alreadyWon() then Success(())
          else if number < attempts then { pause(RaceBackoffMillis * number); attempt(number + 1) }
          else Failure(raced)
        case other => other
      }
    attempt(1)
  }

  /** Back to exactly the index that was there after a conversion the duplicates refused:
   *  `prepareUnique` alone would start refusing writes that a plain index accepts, which is a
   *  decision for whoever dedupes the rows. A rollback that fails leaves the index doing exactly
   *  that, so it is named in the `reason` the ERROR line and the outcome carry, never dropped. */
  private[tools] def afterRollback(reason: String, rollback: () => Unit): String =
    Try(rollback()) match {
      case Success(_)         => reason
      case Failure(exception) =>
        s"$reason, and clearing prepareUnique failed (${exception.getMessage}) — the index now REFUSES new duplicate writes " +
          "until `collMod` sets prepareUnique back to false"
    }

  private def convertToUnique(target: Target, index: String): Outcome = {
    val ns = target.ns
    retryRaced(ConversionAttempts, target.pause)(
      () => { val _ = collMod(target, index, "prepareUnique", value = true); val _ = collMod(target, index, "unique", value = true) },
      () => uniqueNow(target, index)) match {
      case Success(_) =>
        logger.info(s"${target.label}: converted the plain index `$index` on $ns to unique in place.")
        Outcome.ConvertedToUnique
      case Failure(duplicates: MongoCommandException) if duplicates.getErrorCode == CannotConvertIndexToUnique =>
        keptForDuplicates(target, index, duplicates)
      case Failure(denied: MongoCommandException) if denied.getErrorCode == Unauthorized =>
        val reason = "this credential may not run collMod"
        logger.error(s"${target.label}: cannot convert `$index` on $ns to unique — $reason (`readWrite` does not grant it). " +
          s"The non-unique index is kept; grant collMod on ${target.database.name} or run the two collMods by hand.")
        Outcome.NotInPlace(reason)
      case Failure(exception) =>
        logger.error(s"${target.label}: converting `$index` on $ns to unique failed; the non-unique index is kept: ${exception.getMessage}")
        Outcome.NotInPlace(exception.getMessage)
    }
  }

  private def collMod(target: Target, index: String, flag: String, value: Boolean) =
    Await.result(target.database.runCommand(ImmutableDocument(
      "collMod" -> target.collection, "index" -> ImmutableDocument("name" -> index, flag -> value))).toFuture(), Timeout)

  private def uniqueNow(target: Target, index: String): Boolean =
    MongoRead(Timeout)(target.database.getCollection[Document](target.collection).listIndexes().toFuture()) match {
      case ReadOutcome.Answered(specs) => specs.exists { spec =>
        spec.get("name").exists(_.asString.getValue == index) && spec.get("unique").exists(_.asBoolean.getValue)
      }
      case other =>
        logger.warn(s"${target.label}: whether `$index` on ${target.ns} is unique ${other.explain} — read as not unique yet")
        false
    }

  /** The duplicates the conversion was refused over: the key values and documents holding them, named in the ERROR line. */
  private def keptForDuplicates(target: Target, index: String, duplicates: MongoCommandException): Outcome = {
    val groups = Option(duplicates.getResponse.get("violations")).collect { case array: BsonArray => array.getValues.asScala.toSeq }.getOrElse(Nil)
    val documents = groups.map(_.asDocument.getArray("ids", new BsonArray()).size).sum
    val reason = afterRollback(s"${groups.size} key value(s) are held by $documents documents",
      () => { val _ = collMod(target, index, "prepareUnique", value = false) }) // the server's reply: a failure throws
    logger.error(s"${target.label}: cannot make `$index` on ${target.ns} unique — $reason. The non-unique index is kept; " +
      "remove the duplicates and the next boot converts it.")
    Outcome.NotInPlace(reason)
  }
}
