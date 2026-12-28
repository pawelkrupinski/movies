package services.movies

import com.mongodb.{MongoCommandException, MongoSocketReadTimeoutException, ServerAddress}
import org.bson.{BsonArray, BsonDocument, BsonInt32, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * `isInvalid` decides whether a persisted resume token must be THROWN AWAY. Getting it
 * wrong is silent and total: the token is kept, every reopen resumes from it, the server
 * rejects it the same way, and the change stream never comes back — which is exactly what
 * happened to all three workers after the 2026-08-29 Mongo migration.
 *
 * The payloads below are the real ones from that incident (`kinowo.movies`) and from the
 * oplog-window case, trimmed to the fields the predicate reads.
 */
class ChangeStreamResumeTokenSpec extends AnyFlatSpec with Matchers {

  private def commandFailure(code: Int, codeName: String, errmsg: String, labels: Seq[String]): MongoCommandException = {
    val response = new BsonDocument()
      .append("ok", new BsonInt32(0))
      .append("code", new BsonInt32(code))
      .append("codeName", new BsonString(codeName))
      .append("errmsg", new BsonString(errmsg))
    if labels.nonEmpty then {
      val array = new BsonArray()
      labels.foreach(l => array.add(new BsonString(l)))
      response.append("errorLabels", array)
    }
    new MongoCommandException(response, new ServerAddress("10.20.0.10", 27017))
  }

  // THE MIGRATION SHAPE. A dump-and-restore drops every collection, so a token persisted
  // before the restore points into an oplog the restored collection no longer shares. The
  // server answers 280 / NonResumableChangeStreamError — NOT the 286 the predicate used to
  // be written around — and resuming from that token can only ever fail again.
  "isInvalid" should "reject a token the server says was not found (ChangeStreamFatalError 280)" in {
    val e = commandFailure(280, "ChangeStreamFatalError",
      "Executor error during aggregate command on namespace: kinowo.movies :: caused by :: " +
        "cannot resume stream; the resume token was not found. {_data: \"826A92A31D00000103\"}",
      Seq("NonResumableChangeStreamError"))
    ChangeStreamResumeToken.isInvalid(e) shouldBe true
  }

  it should "reject anything the driver labels NonResumableChangeStreamError, whatever the code" in {
    val e = commandFailure(1234, "SomeFutureChangeStreamError", "the cursor cannot continue",
      Seq("NonResumableChangeStreamError"))
    ChangeStreamResumeToken.isInvalid(e) shouldBe true
  }

  // Found by the integration test that drops the collection: a drop invalidates the cursor,
  // the invalidate event's token is what got saved, and the server refuses to resume from it
  // — with NO error label, so only the code and message identify it.
  it should "reject the token an invalidate notification left behind (InvalidResumeToken 260)" in {
    val e = commandFailure(260, "InvalidResumeToken",
      "Attempting to resume a change stream using 'resumeAfter' is not allowed from an invalidate notification", Nil)
    ChangeStreamResumeToken.isInvalid(e) shouldBe true
  }

  it should "reject a token that fell out of the oplog window (ChangeStreamHistoryLost 286)" in {
    val e = commandFailure(286, "ChangeStreamHistoryLost",
      "Resume of change stream was not possible, as the resume point may no longer be in the oplog.", Nil)
    ChangeStreamResumeToken.isInvalid(e) shouldBe true
  }

  // The other half of the contract: a token must NOT be discarded for a transient failure.
  // Clearing it there would silently skip every event that landed during the blip, since
  // the next open would start at "now" instead of replaying from the saved position.
  it should "keep the token across a transient blip" in {
    val timeout = new MongoSocketReadTimeoutException(
      "Timeout while receiving message", new ServerAddress("10.20.0.10", 27017), new java.io.IOException("read timed out"))
    ChangeStreamResumeToken.isInvalid(timeout) shouldBe false
    ChangeStreamResumeToken.isInvalid(commandFailure(11602, "InterruptedDueToReplStateChange",
      "operation was interrupted", Nil)) shouldBe false
    ChangeStreamResumeToken.isInvalid(new RuntimeException("connection reset")) shouldBe false
  }

  // THE GENERATION GUARD. A position is only advanced once its event is APPLIED, on the
  // apply thread — so an event queued before an invalid-token `clear()` can finish after it.
  // Letting it advance would re-arm the very token the clear threw away, and the next open
  // would resume from it and fail the same way.
  "advance" should "ignore a position captured before a clear()" in {
    val token = new ChangeStreamResumeToken(ChangeStreamId("movies"), ResumeTokenStore.Ephemeral, stopwatch = new _root_.tools.Stopwatch(() => 0L))
    val stale = token.generation
    token.clear()

    token.advance(new BsonDocument("_data", new BsonString("before-clear")), stale)
    token.current shouldBe None

    token.advance(new BsonDocument("_data", new BsonString("after-clear")), token.generation)
    token.current shouldBe Some(new BsonDocument("_data", new BsonString("after-clear")))
  }

  // A clean shutdown's save writes SYNCHRONOUSLY; an acknowledgement (the apply thread's advance) arriving meanwhile
  // must not wait for that write -- it held the token's monitor across the store's IO.
  "advance" should "not wait for a synchronous save still writing" in {
    val writing, release = new java.util.concurrent.CountDownLatch(1)
    val store = new ResumeTokenStore {
      def load(streamId: ChangeStreamId) = tools.ReadOutcome.none("test")
      def save(streamId: ChangeStreamId, token: BsonDocument, mode: ResumeTokenSave) = {
        writing.countDown(); release.await(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); scala.concurrent.Future.unit
      }
      def clear(streamId: ChangeStreamId, lastSave: scala.concurrent.Future[Unit]): Unit = ()
    }
    val token = new ChangeStreamResumeToken(ChangeStreamId("movies"), store, stopwatch = new _root_.tools.Stopwatch(() => 0L))
    token.advance(new BsonDocument("_data", new BsonString("one")), token.generation)
    val pool = java.util.concurrent.Executors.newFixedThreadPool(2)
    try {
      val saving = pool.submit[Unit](() => token.save(ResumeTokenSave.Now))
      writing.await(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
      // returns while the write is still held open: bounded, so a regression fails rather than hangs
      pool.submit[Unit](() => token.advance(new BsonDocument("_data", new BsonString("two")), token.generation)).get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
      token.current shouldBe Some(new BsonDocument("_data", new BsonString("two")))
      release.countDown()
      saving.get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
    } finally { release.countDown(); pool.shutdownNow() }
  }

  private def unreadableToken(failures: Int) = new ChangeStreamResumeToken(ChangeStreamId("movies"), ResumeTokenStore.Ephemeral, stopwatch = new _root_.tools.Stopwatch(() => 0L)) {
    private var left = failures
    override def load(): tools.ReadOutcome[BsonDocument] =
      if left > 0 then { left -= 1; tools.ReadOutcome.Failed(tools.ReadFailure.Thrown(new MongoSocketReadTimeoutException("slow", new ServerAddress(), new java.io.IOException("read timed out")))) }
      else tools.ReadOutcome.Answered(new BsonDocument("_data", new BsonString("saved")))
  }

  // An unreadable position is not "none saved": opening at now skips every change since the
  // save. The open is deferred (and retried on the reopen backoff) — a few times, then it opens
  // at now anyway, since a cursor that never opens is worse than one that skips.
  "openFrom" should "defer an open whose saved position could not be read, then open from it once it can" in {
    val token = unreadableToken(failures = 1)
    token.openFrom() shouldBe ChangeStreamResumeToken.Position.Deferred
    token.openFrom() shouldBe ChangeStreamResumeToken.Position.At(Some(new BsonDocument("_data", new BsonString("saved"))))
  }

  it should "open at now once the position has stayed unreadable for every allowed deferral" in {
    val token = unreadableToken(failures = 100)
    (1 to ChangeStreamResumeToken.MaxDeferredOpens).foreach(_ => token.openFrom() shouldBe ChangeStreamResumeToken.Position.Deferred)
    token.openFrom() shouldBe ChangeStreamResumeToken.Position.At(None)
    token.openFrom() shouldBe ChangeStreamResumeToken.Position.Deferred   // a fresh run of deferrals for the next open
  }

  "ChangeStreamResumeToken.opening" should "decide the open from the read and the deferrals so far alone" in {
    import ChangeStreamResumeToken.{Opening, Position}
    val saved  = new BsonDocument("_data", new BsonString("saved"))
    val failed = tools.ReadOutcome.fromFailure(new java.io.IOException("down"))
    ChangeStreamResumeToken.opening(tools.ReadOutcome.Answered(saved), 2, ChangeStreamId("movies")) shouldBe Opening(Position.At(Some(saved)), 0, None)
    ChangeStreamResumeToken.opening(failed, 0, ChangeStreamId("movies")) match {
      case Opening(Position.Deferred, 1, Some(_)) => succeed
      case other                                  => fail(s"expected a deferred opening, got $other")
    }
    ChangeStreamResumeToken.opening(failed, ChangeStreamResumeToken.MaxDeferredOpens, ChangeStreamId("movies")) match {
      case Opening(Position.At(None), 0, Some(_)) => succeed
      case other                                  => fail(s"expected an opening at no position, got $other")
    }
  }

  "a save" should "be due when forced, before any save, or once the throttle has passed since the last" in {
    ChangeStreamResumeToken.due(ResumeTokenSave.Now, sinceLastSaveMillis = Some(0L)) shouldBe true
    ChangeStreamResumeToken.due(ResumeTokenSave.WhenDue, sinceLastSaveMillis = None) shouldBe true
    ChangeStreamResumeToken.due(ResumeTokenSave.WhenDue, sinceLastSaveMillis = Some(4999L)) shouldBe false
    ChangeStreamResumeToken.due(ResumeTokenSave.WhenDue, sinceLastSaveMillis = Some(5000L)) shouldBe true
  }
}
