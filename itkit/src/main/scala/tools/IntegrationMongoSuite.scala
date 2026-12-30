package tools

import org.scalatest.Assertions
import org.mongodb.scala.{ObservableFuture, SingleObservableFuture}

/**
 * A suite that writes to a real Mongo: the target it resolved from its configuration, checked
 * at construction — the suite is CANCELLED when no `MONGODB_URI` is set, and refused outright
 * when the URI names a real, credentialed cluster ([[IntegrationMongo]]).
 *
 * This replaces the three lines every `it/` spec used to open with (an `assume` on the raw
 * variable, the throwaway guard, and a second raw read for the URI) with one mix-in that
 * reads the process once, through [[SuiteConfiguration]].
 */
trait IntegrationMongoSuite extends SuiteConfiguration { this: Assertions =>

  protected final val mongoTarget: IntegrationMongoTarget = {
    val target = IntegrationMongoTarget.from(configuration).getOrElse(cancel("MONGODB_URI not set"))
    target.requireThrowaway()
    target
  }

  /** `collection`'s indexes, which `matching` must accept at least one of; a miss prints them all. */
  protected final def shouldHaveIndex(db: org.mongodb.scala.MongoDatabase, collection: String)(matching: org.mongodb.scala.Document => Boolean): org.scalatest.Assertion = {
    val indexes = scala.concurrent.Await.result(db.getCollection[org.mongodb.scala.Document](collection).listIndexes().toFuture(), SpecTimeouts.Io)
    withClue(s"indexes: ${indexes.map(_.toJson())}\n")(assert(indexes.exists(matching)))
  }

  /** A throwaway database named `label`, its client recording every `find` command it sends (for `body` to clear and read), dropped
   *  and closed after `body`. */
  protected final def withFinds(label: String)(body: (org.mongodb.scala.MongoDatabase, java.util.concurrent.ConcurrentLinkedQueue[org.bson.BsonDocument]) => Unit): Unit = {
    val finds = new java.util.concurrent.ConcurrentLinkedQueue[org.bson.BsonDocument]()
    withListener(label, ListeningMongo.onStarted(event => if event.getCommandName == "find" then { val _ = finds.add(event.getCommand.clone()) }))(body(_, finds))
  }

  /** As [[withFinds]], recording the name of every command. */
  protected final def withCommandNames(label: String)(body: (org.mongodb.scala.MongoDatabase, java.util.concurrent.ConcurrentLinkedQueue[String]) => Unit): Unit = {
    val commands = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    withListener(label, ListeningMongo.onStarted(event => { commands.add(event.getCommandName); () }))(body(_, commands))
  }

  /** What [[withWriteConcerns]] reads of a write sent with [[MongoWriteConcerns.Bookkeeping]]. */
  protected final val BookkeepingConcern: String = """{"w": 1, "j": false}"""

  /** As [[withFinds]], recording the `writeConcern` of every write command (insert, update, delete, findAndModify) as the
   *  server received it -- `"null"` for a command that carried none, so the cluster default applied. */
  protected final def withWriteConcerns(label: String)(body: (org.mongodb.scala.MongoDatabase, () => Seq[String]) => Unit): Unit = {
    val concerns = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    val writes   = Set("insert", "update", "delete", "findAndModify")
    withListener(label, ListeningMongo.onStarted(event =>
      if writes(event.getCommandName) then { val _ = concerns.add(String.valueOf(event.getCommand.get("writeConcern"))) }))(
      body(_, () => concerns.toArray.toSeq.map(String.valueOf)))
  }

  /** A throwaway database named `label`, its client telling `listener` of every command, dropped and closed after `body`. */
  protected final def withListener(label: String, listener: com.mongodb.event.CommandListener)(body: org.mongodb.scala.MongoDatabase => Unit): Unit = {
    val client = ListeningMongo.client(mongoTarget, listener)
    val db = client.getDatabase(IntegrationCorpusDatabase.named(mongoTarget, label))
    try body(db)
    finally {
      scala.concurrent.Await.result(db.drop().toFuture(), SpecTimeouts.Io)
      client.close()
    }
  }
}
