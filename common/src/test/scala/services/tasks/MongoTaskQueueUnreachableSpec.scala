package services.tasks

import models.TaskType

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import models.EnqueueResult

/**
 * `MongoTaskQueue` against a Mongo that cannot be reached at all — the one failure
 * a unit spec can produce without a server. Every op here dies in server selection
 * after 200ms, which stands in for any driver error (a step-down, a socket reset,
 * a timeout) on the path that matters: the queue must REPORT the failure, not
 * dress it up as a healthy answer.
 */
class MongoTaskQueueUnreachableSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  // Port 1 refuses instantly; the short selection timeout keeps each op to ~200ms.
  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private val queue  = new MongoTaskQueue(Some(client.getDatabase("unreachable")), "tasks")

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  private val t0 = Instant.parse("2026-06-07T12:00:00Z")

  // A Mongo error used to come back as `Duplicate` — "already queued" — so the caller
  // dropped the task believing it was in hand, and nothing ever ran it.
  "MongoTaskQueue.enqueue" should "report a Mongo failure as Failed, not as a duplicate" in {
    queue.enqueue(TaskType.ScrapeCinema, "scrape|kino-x", submittedAt = t0) match {
      case EnqueueResult.Failed(_) => succeed
      case other                   => fail(s"expected Failed, got $other")
    }
  }

  // A count that could not be read used to come back as 0 — indistinguishable from
  // an empty queue, which is exactly the answer that lets the reaper pile on more work.
  "MongoTaskQueue.waitingCount" should "throw on a Mongo failure rather than answer 0" in {
    an[Exception] should be thrownBy queue.waitingCount(TaskType.ScrapeCinema)
  }

  // The same reading one level up: `countByState` and `monitor` used to answer an
  // empty map / an empty active list, which the worker's metrics exported as a queue
  // depth of 0 and its heartbeat logged as "waiting=0" — an idle pool, not a blind one.
  "MongoTaskQueue.countByState" should "throw on a Mongo failure rather than answer an empty queue" in {
    an[Exception] should be thrownBy queue.countByState()
  }

  "MongoTaskQueue.monitor" should "throw on a Mongo failure rather than answer an empty queue" in {
    an[Exception] should be thrownBy queue.monitor(10)
  }

  // A failed reap came back as 0 — nothing expired — so the lease reaper's tick completed while Mongo refused every
  // reap, and no lost lease ever came back with no alert to say so.
  "MongoTaskQueue.reapExpiredLeases" should "throw on a Mongo failure rather than answer that none expired" in {
    an[Exception] should be thrownBy queue.reapExpiredLeases(t0)
  }
}

// The two task filters every dedup-keyed write goes through: a live task by its key, and the same while it waits.
class MongoTaskQueueFiltersSpec extends AnyFlatSpec with Matchers {
  private def bson(filter: org.bson.conversions.Bson): String =
    filter.toBsonDocument(classOf[org.bson.BsonDocument], com.mongodb.MongoClientSettings.getDefaultCodecRegistry).toJson

  "MongoTaskQueue.activeFilter" should "match the live task holding the key" in {
    bson(MongoTaskQueue.activeFilter("scrape|kino-x")) shouldBe """{"$and": [{"dedupKey": "scrape|kino-x"}, {"active": true}]}"""
  }

  "MongoTaskQueue.waitingFilter" should "add the waiting state to the live task's filter" in {
    bson(MongoTaskQueue.waitingFilter("scrape|kino-x")) should include(""""active": true""")
    bson(MongoTaskQueue.waitingFilter("scrape|kino-x")) should include(s""""state": "${TaskState.Waiting}"""")
  }
}
