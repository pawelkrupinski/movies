package services.users

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.Try

import com.mongodb.client.model.{FindOneAndUpdateOptions, ReturnDocument, Updates}
import models.{User, UserId}
import org.bson.codecs.EncoderContext
import org.bson.{BsonDocument, BsonDocumentWriter, BsonInt32}
import org.mongodb.scala.bson.conversions.Bson
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoCollection, MongoDatabase, SingleObservableFuture}
import play.api.Logging
import scala.util.control.NonFatal

/**
 * The read side of the users store: what a caller that only resolves the
 * signed-in visitor (`SignedInUser` and the controllers over it, Facebook's
 * data-deletion callback) needs. Every [[UserRepository]] is one.
 */
trait UserLookup {

  /** Look up by id (= lowercased email). Used on every authenticated
   *  request after session decode, and during OAuth callback.
   *
   *  Every lookup THROWS when the store cannot be read: `None` is "no such user",
   *  and each caller acts on that answer. */
  def findById(id: UserId): Option[User]

  def findByProviderSub(provider: String, providerSub: String): Option[User]
}

/**
 * Persistent store for authenticated users. Identity is the user's
 * email (lowercased) — logging in with Google, Facebook, or Apple
 * using the same email accesses the same account and state.
 *
 * The trait is what the callers that write (AuthController, OauthAccounts,
 * AccountDeletion) see; read-only ones take its [[UserLookup]].
 * `MongoUserRepository` is the production store, `InMemoryUserRepository` the test
 * one. Pattern mirrors `MovieRepository`.
 */
trait UserRepository extends UserLookup {
  def enabled: Boolean

  /** THROWS when the store cannot perform it — see [[AccountDeletion]]. */
  def delete(id: UserId): Unit

  /** Write `user` as the whole row — except `sessionVersion`, which never
   *  moves backwards: the store keeps the higher of its own and `user`'s. A
   *  sign-in writes back a copy it read a moment earlier, and a revoke landing
   *  in between must survive it (see [[revokeSessions]]).
   *
   *  Answers the row as stored by that same step, so a sign-in puts the version
   *  the row now holds in its cookie rather than its stale copy's, which the
   *  revoke already killed. THROWS when the store could not write. */
  def upsert(user: User): User

  /** Logout, which signs out everywhere: bump `id`'s `sessionVersion` by one in ONE atomic
   *  step and answer the row right after it — `None` when there is no such row
   *  (or the store could not write). Never a read-then-write, which two
   *  requests at once could each bump to the same value. */
  def revokeSessions(id: UserId): Option[User]

  def close(): Unit
}

/**
 * MongoDB-backed `UserRepository`. Persists to the `users` collection of the
 * database the composition root hands in (`UsersWiring`, on the shared
 * `MongoConnection`). `None` (no Mongo configured, or the connection failed)
 * leaves it a no-op: local dev without Mongo keeps the OAuth flow working with
 * a session-only user that doesn't persist. It never opens a client of its own.
 */
class MongoUserRepository(database: Option[MongoDatabase]) extends UserRepository with Logging {
  private val ReadTimeout = 10.seconds
  private val WriteTimeout = 10.seconds

  private lazy val coll: Option[MongoCollection[User]] = database.map { db =>
    // UNIQUE, because `id` is the key every write addresses: `upsert` is a findOneAndUpdate
    // with `upsert(true)` on it, and two concurrent first sign-ins of one email (the app and
    // the site, a double callback) could each insert a row without a unique index — after
    // which `findById` answers either and `delete` (the data-deletion path) leaves the other.
    // `MongoIndex` converts the earlier plain index in place. Loud, not fatal: an index not
    // in place (duplicate rows already there) is an ERROR, but the store keeps serving.
    tools.MongoIndex.ensure(db, "users", org.mongodb.scala.model.Indexes.ascending("id"),
      new org.mongodb.scala.model.IndexOptions().unique(true), "users", tools.Sleep.BlockingMillis) match {
      case tools.MongoIndex.Outcome.NotInPlace(reason) =>
        logger.error(s"users has NO unique id index ($reason). A sign-in race can write a second row for one account.")
      case _ => ()
    }
    db.withCodecRegistry(UserCodecs.registry).getCollection[User]("users")
  }

  def enabled: Boolean = coll.isDefined

  def findById(id: UserId): Option[User] = coll.flatMap { c =>
    // A read failure PROPAGATES: `None` means "no such row", and callers act on it —
    // sign the visitor out, rebuild the user as new, confirm a deletion that never ran.
    Await.result(c.find(Filters.eq("id", id.value)).headOption(), ReadTimeout)
  }

  def findByProviderSub(provider: String, providerSub: String): Option[User] = coll.flatMap { c =>
    Await.result(
      c.find(Filters.and(Filters.eq("provider", provider), Filters.eq("providerSub", providerSub)))
       .headOption(),
      ReadTimeout
    )
  }

  // A failure PROPAGATES, as a read's does: the deletion's callers answer "done" on return.
  def delete(id: UserId): Unit = coll.foreach { c =>
    val _ = Await.result(c.deleteOne(Filters.eq("id", id.value)).toFuture(), WriteTimeout)
  }

  // A failure PROPAGATES: a sign-in hands out a cookie naming the row this returns, and
  // one never written is a session every later request reads as signed out.
  def upsert(user: User): User = coll.fold(user) { c =>
    Option(Await.result(c.findOneAndUpdate(Filters.eq("id", user.id.value), MongoUserRepository.upsertPipeline(user),
      new FindOneAndUpdateOptions().upsert(true).returnDocument(ReturnDocument.AFTER)).toFuture(), WriteTimeout))
      .getOrElse(user)
  }

  def revokeSessions(id: UserId): Option[User] = coll.flatMap { c =>
    Try(Option(Await.result(c.findOneAndUpdate(Filters.eq("id", id.value), Updates.inc("sessionVersion", 1),
      new FindOneAndUpdateOptions().returnDocument(ReturnDocument.AFTER)).toFuture(), WriteTimeout)))
      .recover { case NonFatal(exception) =>
        logger.error(s"UserRepository.revokeSessions($id) failed: ${exception.getMessage}")
        None
      }.getOrElse(None)
  }

  def close(): Unit = ()
}

object MongoUserRepository {

  /** The whole row as `user` has it — a `$replaceWith`, so a `None` field the
   *  codec leaves out is gone afterwards, exactly as a replace would leave it —
   *  but with `sessionVersion` the higher of the stored one and `user`'s (see
   *  `UserRepository.upsert`). The row travels inside `$literal`, since user
   *  text starting with `$` would otherwise read as a field path. */
  private[users] def upsertPipeline(user: User): Seq[Bson] = {
    val row = new BsonDocument()
    UserCodecs.registry.get(classOf[User]).encode(new BsonDocumentWriter(row), user, EncoderContext.builder().build())
    row.remove("sessionVersion")
    import tools.MongoExpressions.{field, literal, op}
    val stored         = op("$ifNull", field("sessionVersion"), new BsonInt32(0))
    val sessionVersion = new BsonDocument("sessionVersion", op("$max", stored, new BsonInt32(user.sessionVersion)))
    Seq(new BsonDocument("$replaceWith", op("$mergeObjects", literal(row), sessionVersion)))
  }
}

/**
 * In-memory `UserRepository` for tests. Trivial map keyed by `id` plus an
 * index on `(provider, providerSub)` so the lookup signatures both
 * stay O(1). Never persists anything across instances — every spec
 * starts with a fresh empty store. Each user is kept as `users` stores it: written
 * through its codec to BSON and read back.
 */
open class InMemoryUserRepository extends UserRepository {
  /** Both indexes as one immutable value, swapped atomically: a reader sees a state that was whole, never a write half done. */
  private final case class State(byId: Map[UserId, User], bySub: Map[(String, String), UserId])
  private val state  = new java.util.concurrent.atomic.AtomicReference(State(Map.empty, Map.empty))
  private val stored = tools.BsonRoundTrip.throughCodec(UserCodecs.registry.get(classOf[User]))

  def enabled: Boolean = true

  def findById(id: UserId): Option[User] = state.get.byId.get(id)

  def findByProviderSub(provider: String, providerSub: String): Option[User] = {
    val now = state.get
    now.bySub.get((provider, providerSub)).flatMap(now.byId.get)
  }

  def upsert(user: User): User = {
    // The user this update stored, read off the state it made (never a var written inside the update function).
    state.updateAndGet { was =>
      val kept = stored(user.copy(sessionVersion = was.byId.get(user.id).map(_.sessionVersion).fold(user.sessionVersion)(_ max user.sessionVersion)))
      // Account linking can change a user's (provider, providerSub) pair —
      // sweep out any stale entries pointing to this id before re-indexing.
      // Mongo's overwrite-on-upsert gives the same effect naturally; the
      // in-memory impl has to do it explicitly.
      State(was.byId.updated(user.id, kept), was.bySub.filterNot(_._2 == user.id).updated((user.provider, user.providerSub), user.id))
    }.byId(user.id)
  }

  def revokeSessions(id: UserId): Option[User] = {
    // The revoked user, read off the state this update made: absent there when it was absent before.
    state.updateAndGet { was =>
      was.byId.get(id).map(found => stored(found.copy(sessionVersion = found.sessionVersion + 1)))
        .fold(was)(user => was.copy(byId = was.byId.updated(id, user)))
    }.byId.get(id)
  }

  def delete(id: UserId): Unit = {
    state.updateAndGet(was => was.byId.get(id).fold(was)(u => State(was.byId - id, was.bySub - ((u.provider, u.providerSub)))))
    ()
  }

  def close(): Unit = ()
}
