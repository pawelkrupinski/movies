package services

import scala.concurrent.Await
import scala.concurrent.duration.*

import models.Country
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoDatabase, SingleObservableFuture}
import tools.MongoErrors

/** Which country a Mongo database belongs to.
  *
  * Every worker prunes its country's read model against its own corpus, so two
  * countries writing one database delete each other's cards on every sweep. Each
  * database is per country by default (`MongoAddress.databaseFor`), and an explicit
  * `MONGODB_DB` overrides that for local development — which is exactly the knob a
  * mis-set deployment turns into the shared-database failure. The first worker to
  * boot stamps the database with its country; a later worker for another country
  * refuses to start rather than take the database over.
  */
final class DatabaseOwner(database: MongoDatabase) {
  private val ReadTimeout = 10.seconds
  private val WriteTimeout = 10.seconds
  private val owners = database.getCollection[Document](DatabaseOwner.Collection)

  /** The country stamped on this database, if any. */
  def owner(): Option[String] =
    Await.result(owners.find(Filters.eq("_id", DatabaseOwner.Id)).first().toFutureOption(), ReadTimeout)
      .flatMap(_.get("country").map(_.asString().getValue))

  /** Stamp `country` on this database, or throw when another country already owns it.
   *
   *  Insert FIRST, then read on a collision: `_id` is unique, so of two workers claiming
   *  at once exactly one insert lands. Reading first let both see an unowned database
   *  and both stamp it, the second overwriting the first while the first kept running. */
  def claim(country: Country): Unit = {
    val _ = MongoErrors.unlessDuplicateKey(Await.result(owners.insertOne(  // a duplicate is the stamp already there
      Document("_id" -> DatabaseOwner.Id, "country" -> country.code)).toFuture(), WriteTimeout))
    DatabaseOwner.refusal(database.name, country, owner()).foreach[Unit](throw _)
  }
}

object DatabaseOwner {
  val Collection = "database_owner"
  val Id         = "owner"

  /** The conflict of running `country` on the database `name` that `owner` has stamped: None when it is unstamped or
   *  `country`'s own. */
  def refusal(name: String, country: Country, owner: Option[String]): Option[DatabaseOwnershipConflict] =
    owner.filter(_ != country.code).map { other =>
      new DatabaseOwnershipConflict(
        s"database '$name' belongs to country '$other', refusing to run '${country.code}' on it: " +
          "two countries on one database prune each other's read model. Unset MONGODB_DB or point it at " +
          s"'${country.mongoDb}'.")
    }

  /** The [[MongoConnection]] `onConnected` hook of a writer of `country`'s corpus: claim the database for it. */
  def claimFor(country: Country): MongoDatabase => Unit = new DatabaseOwner(_).claim(country)
}

/** Another country's stamp on the database: reachable, and refused for good — no retry changes
 *  the owner. What the background reconnect gives up on; every other failure it keeps retrying. */
final class DatabaseOwnershipConflict(message: String) extends IllegalStateException(message)
