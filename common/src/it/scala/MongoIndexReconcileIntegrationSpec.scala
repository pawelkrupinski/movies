package tools

import org.mongodb.scala.model.{IndexOptions, Indexes}
import org.mongodb.scala.{Document, MongoDatabase, ObservableFuture, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Await

/** What [[MongoIndex.ensure]] makes of an index already in the way of the wanted one, against a real mongod: each
 *  conflict `createIndex` answers (85, 86) settled the one way it can be without ever dropping the old index. */
class MongoIndexReconcileIntegrationSpec extends AnyFlatSpec with Matchers with IntegrationMongoSuite {

  private val Collection = "reconciled"

  private def withDatabase(suite: String)(body: MongoDatabase => Unit): Unit =
    IntegrationCorpusDatabase.withDatabase(mongoTarget, suite)(body)

  private def existing(db: MongoDatabase, keys: org.bson.conversions.Bson, options: IndexOptions): Unit = {
    Await.result(db.getCollection[Document](Collection).createIndex(keys, options).toFuture(), SpecTimeouts.Io)
    ()
  }

  private def indexes(db: MongoDatabase): Seq[(String, Boolean)] =
    Await.result(db.getCollection[Document](Collection).listIndexes().toFuture(), SpecTimeouts.Io)
      .map(index => index("name").asString.getValue -> index.get("unique").exists(_.asBoolean.getValue))
      .filterNot(_._1 == "_id_").sortBy(_._1)

  private def ensure(db: MongoDatabase, options: IndexOptions): MongoIndex.Outcome =
    MongoIndex.ensure(db, Collection, Indexes.ascending("a"), options, "reconcile-spec", _ => ())

  "an index of the same spec under another name" should "be the wanted one, present" in withDatabase("index-same-spec") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().name("custom"))
    ensure(db, IndexOptions()) shouldBe MongoIndex.Outcome.Present
    indexes(db) shouldBe Seq("custom" -> false)
  }

  "an index of the wanted name on other keys" should "be left as it is, the wanted one not in place" in withDatabase("index-other-keys") { db =>
    existing(db, Indexes.ascending("b"), IndexOptions().name("a_1"))
    ensure(db, IndexOptions()) shouldBe MongoIndex.Outcome.NotInPlace("an index named `a_1` exists on other keys")
    indexes(db) shouldBe Seq("a_1" -> false)
  }

  "a plain index differing in more than uniqueness" should "be kept, the wanted one not in place" in withDatabase("index-differs") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    ensure(db, IndexOptions().unique(true).sparse(true)) match {
      case MongoIndex.Outcome.NotInPlace(reason) => reason should include("differs in more than uniqueness")
      case other                                 => fail(s"converted what it cannot: $other")
    }
    indexes(db) shouldBe Seq("a_1" -> false)
  }

  "a unique index where a plain one is wanted" should "be kept unique, the wanted one not in place" in withDatabase("index-unique-kept") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().unique(true))
    ensure(db, IndexOptions()) match {
      case MongoIndex.Outcome.NotInPlace(reason) => reason should include("is unique and a plain one is wanted")
      case other                                 => fail(s"settled what it cannot: $other")
    }
    indexes(db) shouldBe Seq("a_1" -> true)
  }

  "a plain index where a unique one is wanted" should "be converted in place" in withDatabase("index-to-unique") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    ensure(db, IndexOptions().unique(true)) shouldBe MongoIndex.Outcome.ConvertedToUnique
    indexes(db) shouldBe Seq("a_1" -> true)
  }

  // The ERROR lines of `MongoIndex` are the ones infra's WorkerErrorLogRate / WebErrorLogRate page on: an operator must rebuild the
  // index by hand, so each refusal's text (which names the index, the namespace and the reason) is asserted, from the real server's answer.
  private def errorsOf(ensured: => MongoIndex.Outcome): Seq[String] =
    LogCapture.errorsThisThread("tools.MongoIndex") { val _ = ensured }

  "an index of the wanted name on other keys" should "be logged at ERROR, naming the wanted index" in withDatabase("index-other-keys-log") { db =>
    existing(db, Indexes.ascending("b"), IndexOptions().name("a_1"))
    val lines = errorsOf(ensure(db, IndexOptions()))
    lines shouldBe Seq(s"reconcile-spec: cannot build `a_1` {\"a\": 1} on ${db.name}.$Collection — an index named `a_1` exists on other keys; it is left as it is.")
  }

  "a plain index differing in more than uniqueness" should "be logged at ERROR, telling the operator to rebuild it" in withDatabase("index-differs-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().sparse(true))
    val lines = errorsOf(ensure(db, IndexOptions().unique(true)))
    lines should have size 1
    lines.head should startWith (s"reconcile-spec: cannot build `a_1` on ${db.name}.$Collection in place — the existing index ")
    lines.head should endWith ("differs in more than uniqueness; the old index is kept. Rebuild it by hand.")
  }

  "a unique index where a plain one is wanted" should "be logged at ERROR, the unique index kept" in withDatabase("index-unique-kept-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions().unique(true))
    val lines = errorsOf(ensure(db, IndexOptions()))
    lines should have size 1
    lines.head should startWith (s"reconcile-spec: cannot build `a_1` on ${db.name}.$Collection — the existing index ")
    lines.head should endWith ("is unique and a plain one is wanted; the unique index is kept.")
  }

  "a plain index over duplicate keys where a unique one is wanted" should "be logged at ERROR, naming the duplicates and that the plain index is kept" in
    withDatabase("index-duplicates-log") { db =>
      val rows = db.getCollection[Document](Collection)
      Await.result(rows.insertMany(Seq(Document("a" -> "dup"), Document("a" -> "dup"), Document("a" -> "other"))).toFuture(), SpecTimeouts.Io)
      existing(db, Indexes.ascending("a"), IndexOptions())
      val lines = errorsOf(ensure(db, IndexOptions().unique(true)))
      lines shouldBe Seq(s"reconcile-spec: cannot make `a_1` on ${db.name}.$Collection unique — 1 key value(s) are held by 2 documents. " +
        "The non-unique index is kept; remove the duplicates and the next boot converts it.")
    }

  "an index the server refuses for a reason other than a conflict" should "be logged at ERROR with the server's message" in withDatabase("index-refused-log") { db =>
    val lines = errorsOf(ensure(db, IndexOptions().expireAfter(-1L, java.util.concurrent.TimeUnit.SECONDS)))
    lines should have size 1
    lines.head should startWith (s"reconcile-spec: index on ${db.name}.$Collection {\"a\": 1} could not be created: ")
  }

  // The two server replies a plain mongod never gives (it has no auth, and answers every collMod and listIndexes): the real
  // database answers every call but the one named, which fails as a driver error does. WorkerErrorLogRate counts these
  // lines, and each tells an operator what to do: grant `collMod`, or look at the index by hand.
  private def withFailing(db: MongoDatabase, failing: String => Boolean, error: Throwable)(body: MongoDatabase => Unit): Unit = {
    val client = com.mongodb.reactivestreams.client.MongoClients.create(com.mongodb.MongoClientSettings.builder()
      .applyConnectionString(com.mongodb.ConnectionString(mongoTarget.uri.value)).codecRegistry(org.mongodb.scala.MongoClient.DEFAULT_CODEC_REGISTRY).build())
    try body(MongoDatabase(FaultyDatabase(client.getDatabase(db.name), failing, error)))
    finally client.close()
  }

  "an index whose existing twin cannot be listed" should "be logged at ERROR, saying the conflicting index could not be read" in withDatabase("index-unreadable-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    withFailing(db, _ == "listIndexes", new com.mongodb.MongoException("listIndexes boom")) { faulty =>
      val lines = errorsOf(MongoIndex.ensure(faulty, Collection, Indexes.ascending("a"), IndexOptions().unique(true), "reconcile-spec", _ => ()))
      lines shouldBe Seq(s"reconcile-spec: index `a_1` on ${db.name}.$Collection conflicts with an existing one, which could not be read: listIndexes boom")
    }
  }

  "a conversion to unique the credential may not run" should "be logged at ERROR, naming the missing collMod grant" in withDatabase("index-unauthorized-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    val denied = new com.mongodb.MongoCommandException(
      org.bson.BsonDocument.parse("""{"ok": 0, "code": 13, "errmsg": "not authorized on db to execute command collMod"}"""), new com.mongodb.ServerAddress())
    withFailing(db, _ == "runCommand", denied) { faulty =>
      val lines = errorsOf(MongoIndex.ensure(faulty, Collection, Indexes.ascending("a"), IndexOptions().unique(true), "reconcile-spec", _ => ()))
      lines shouldBe Seq(s"reconcile-spec: cannot convert `a_1` on ${db.name}.$Collection to unique — this credential may not run collMod (`readWrite` does not grant it). " +
        s"The non-unique index is kept; grant collMod on ${db.name} or run the two collMods by hand.")
    }
  }

  "a conversion to unique the server fails for another reason" should "be logged at ERROR with the server's message, the plain index kept" in withDatabase("index-conversion-failed-log") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    withFailing(db, _ == "runCommand", new com.mongodb.MongoException("collMod boom")) { faulty =>
      val lines = errorsOf(MongoIndex.ensure(faulty, Collection, Indexes.ascending("a"), IndexOptions().unique(true), "reconcile-spec", _ => ()))
      lines shouldBe Seq(s"reconcile-spec: converting `a_1` on ${db.name}.$Collection to unique failed; the non-unique index is kept: collMod boom")
      indexes(db) shouldBe Seq("a_1" -> false)
    }
  }

  // A conversion two pods race: the loser's collMod answers CommandFailed (125) while the winner's lands. The spec plays the winner
  // in the pause between the loser's attempts, so the loser's next failure finds the index unique and counts as done.
  "a conversion to unique another pod wins while this one is paused" should "end converted, not failed" in withDatabase("index-raced-won") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    val raced = new com.mongodb.MongoCommandException(
      org.bson.BsonDocument.parse("""{"ok": 0, "code": 125, "errmsg": "modified by another thread"}"""), new com.mongodb.ServerAddress())
    val otherPodConverts: Long => Unit = _ => {
      val collMod = (flag: String) => Await.result(db.runCommand(Document("collMod" -> Collection,
        "index" -> Document("name" -> "a_1", flag -> true))).toFuture(), SpecTimeouts.Io)
      collMod("prepareUnique"); collMod("unique"); ()
    }
    withFailing(db, _ == "runCommand", raced) { faulty =>
      MongoIndex.ensure(faulty, Collection, Indexes.ascending("a"), IndexOptions().unique(true), "reconcile-spec", otherPodConverts) shouldBe
        MongoIndex.Outcome.ConvertedToUnique
    }
    indexes(db) shouldBe Seq("a_1" -> true)
  }

  // dropSuperseded runs after a reordered or renamed successor is ensured: the old index goes, and every boot after the first finds it gone.
  private def rows(db: MongoDatabase) = db.getCollection[Document](Collection)

  "a superseded index" should "be dropped, and its absence on every later boot is quiet" in withDatabase("index-superseded") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    existing(db, Indexes.ascending("b"), IndexOptions())
    MongoIndex.dropSuperseded(rows(db), "a_1", "reconcile-spec")
    indexes(db) shouldBe Seq("b_1" -> false)
    val lines = LogCapture.thisThread("tools.MongoIndex") { MongoIndex.dropSuperseded(rows(db), "a_1", "reconcile-spec") }
    lines.filter(_.getLevel.isGreaterOrEqual(ch.qos.logback.classic.Level.WARN)) shouldBe empty
    indexes(db) shouldBe Seq("b_1" -> false)
  }

  "a superseded index of a collection that does not exist" should "be the done state too" in withDatabase("index-superseded-no-collection") { db =>
    MongoIndex.dropSuperseded(db.getCollection[Document]("never-created"), "a_1", "reconcile-spec")
    Await.result(db.listCollectionNames().toFuture(), SpecTimeouts.Io) should not contain "never-created"
  }

  "a superseded index the server refuses to drop" should "stay, the refusal reaching the log at WARN" in withDatabase("index-superseded-refused") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    val warnings = LogCapture.thisThread("tools.MongoIndex") { MongoIndex.dropSuperseded(rows(db), "_id_", "reconcile-spec") }
      .filter(_.getLevel == ch.qos.logback.classic.Level.WARN).map(_.getFormattedMessage)
    warnings should have size 1
    warnings.head should startWith (s"reconcile-spec: the superseded index `_id_` on ${db.name}.$Collection could not be dropped: ")
    indexes(db) shouldBe Seq("a_1" -> false)
  }

  "a conversion whose race cannot be settled because the indexes cannot be read" should "read the index as not unique yet and end not in place" in
    withDatabase("index-raced-unreadable") { db =>
      existing(db, Indexes.ascending("a"), IndexOptions())
      val raced = new com.mongodb.MongoCommandException(
        org.bson.BsonDocument.parse("""{"ok": 0, "code": 125, "errmsg": "modified by another thread"}"""), new com.mongodb.ServerAddress())
      val listings = new java.util.concurrent.atomic.AtomicInteger(0)
      // the first listIndexes is the reconcile's; every later one is the race check's
      val failing: String => Boolean = name => name == "runCommand" || (name == "listIndexes" && listings.incrementAndGet() > 1)
      withFailing(db, failing, raced) { faulty =>
        MongoIndex.ensure(faulty, Collection, Indexes.ascending("a"), IndexOptions().unique(true), "reconcile-spec", _ => ()) shouldBe
          MongoIndex.Outcome.NotInPlace(raced.getMessage)
      }
      indexes(db) shouldBe Seq("a_1" -> false)
    }

  "a superseded index already gone by the server's own account" should "be the done state, nothing logged above INFO" in withDatabase("index-superseded-gone") { db =>
    existing(db, Indexes.ascending("a"), IndexOptions())
    val gone = new com.mongodb.MongoCommandException(
      org.bson.BsonDocument.parse("""{"ok": 0, "code": 27, "errmsg": "index not found with name [a_1]"}"""), new com.mongodb.ServerAddress())
    withFailing(db, _ == "dropIndex", gone) { faulty =>
      val lines = LogCapture.thisThread("tools.MongoIndex") { MongoIndex.dropSuperseded(faulty.getCollection[Document](Collection), "a_1", "reconcile-spec") }
      lines.filter(_.getLevel.isGreaterOrEqual(ch.qos.logback.classic.Level.WARN)) shouldBe empty
    }
    indexes(db) shouldBe Seq("a_1" -> false)
  }
}

/** A driver database that answers like the real one except the calls named in `failing`, which fail as the driver does (a
 *  failed publisher, not a throw): a `listIndexes` of any collection of it, or a `runCommand` of its own. */
private object FaultyDatabase {
  import java.lang.reflect.{InvocationTargetException, Method, Proxy}
  import com.mongodb.reactivestreams.client.MongoDatabase as DriverDatabase
  import org.reactivestreams.{Publisher, Subscriber, Subscription}

  def apply(real: DriverDatabase, failing: String => Boolean, error: Throwable): DriverDatabase =
    proxy[DriverDatabase](real) { (method, args) =>
      if failing(method.getName) then failedPublisher(method, error)
      else if method.getName == "getCollection" then {
        val collection = invoke(real, method, args).asInstanceOf[com.mongodb.reactivestreams.client.MongoCollection[?]]
        proxy[com.mongodb.reactivestreams.client.MongoCollection[?]](collection) { (inner, innerArgs) =>
          if failing(inner.getName) then failedPublisher(inner, error) else invoke(collection, inner, innerArgs)
        }
      }
      else invoke(real, method, args)
    }

  private def invoke(target: AnyRef, method: Method, args: Array[AnyRef]): AnyRef =
    try method.invoke(target, Option(args).getOrElse(Array.empty[AnyRef])*)
    catch { case wrapped: InvocationTargetException => throw wrapped.getCause }

  private def proxy[A](real: AnyRef)(handle: (Method, Array[AnyRef]) => AnyRef): A =
    Proxy.newProxyInstance(getClass.getClassLoader, real.getClass.getInterfaces.filter(_.isInterface), (_, method, args) => handle(method, args)).asInstanceOf[A]

  /** A publisher of the method's own return type (a find, a list) that fails the moment it is subscribed to. */
  private def failedPublisher(method: Method, error: Throwable): AnyRef = {
    val failing: Subscriber[? >: AnyRef] => Unit = subscriber => {
      subscriber.onSubscribe(new Subscription { def request(n: Long): Unit = (); def cancel(): Unit = () })
      subscriber.onError(error)
    }
    Proxy.newProxyInstance(getClass.getClassLoader, Array[Class[?]](method.getReturnType, classOf[Publisher[?]]).distinct, (self, called, args) =>
      if called.getName == "subscribe" then { failing(args(0).asInstanceOf[Subscriber[AnyRef]]); null } else if called.getReturnType.isInstance(self) then self else null)
  }
}
