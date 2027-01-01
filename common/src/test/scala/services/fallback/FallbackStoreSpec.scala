package services.fallback

import org.mongodb.scala.Document
import org.mongodb.scala.bson.{BsonArray, BsonDateTime, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant

class FallbackStoreSpec extends AnyFlatSpec with Matchers {

  private def state(cinema: String, active: Boolean) = FallbackState(
    cinema = cinema, active = active, fallbackSource = "Filmweb", fallbackRef = Some("7"),
    failingSince = Some(Instant.ofEpochMilli(500)),
    since = Some(Instant.ofEpochMilli(1000)), lastReason = Some("down"),
    consecutiveFailures = 1, lastPrimaryProbeAt = Some(Instant.ofEpochMilli(1200)),
    nextPrimaryProbeAt = Some(Instant.ofEpochMilli(2000)), updatedAt = Instant.ofEpochMilli(3000),
    history = List(FallbackEvent(Instant.ofEpochMilli(1000), FallbackEvent.Enter, "down"))
  )

  "InMemoryFallbackStore" should "store, read back, overwrite and list states" in {
    val store = new InMemoryFallbackStore
    store.get("Kino Praha") shouldBe None
    store.findAll() shouldBe empty

    store.put(state("Kino Praha", active = true))
    store.get("Kino Praha").map(_.active) shouldBe Some(true)

    // put on the same cinema overwrites (keyed by cinema name)
    store.put(state("Kino Praha", active = false))
    store.get("Kino Praha").map(_.active) shouldBe Some(false)

    store.put(state("Kino Elektronik", active = true))
    store.findAll().map(_.cinema).toSet shouldBe Set("Kino Praha", "Kino Elektronik")
  }

  "MongoFallbackStore.fromDocument" should "round-trip a full document incl. string-encoded history" in {
    val document = Document(
      "_id"                 -> "Kino Praha",
      "active"              -> true,
      "filmwebCinemaId"     -> 2180,
      "failingSince"        -> BsonDateTime(500L),
      "since"               -> BsonDateTime(1000L),
      "lastReason"          -> "RuntimeException: down",
      "consecutiveFailures" -> 2,
      "lastPrimaryProbeAt"  -> BsonDateTime(1500L),
      "nextPrimaryProbeAt"  -> BsonDateTime(2000L),
      "updatedAt"           -> BsonDateTime(3000L),
      "history"             -> BsonArray(
        BsonString("1000\tENTER\tdown"),
        BsonString("1500\tPROBE_FAILED\tstill down")
      ),
      "alerted"             -> true   // written before the field was dropped: ignored
    )

    MongoFallbackStore.fromDocument(document) shouldBe Some(FallbackState(
      cinema = "Kino Praha", active = true, fallbackSource = "Filmweb", fallbackRef = Some("2180"),
      failingSince = Some(Instant.ofEpochMilli(500)),
      since = Some(Instant.ofEpochMilli(1000)), lastReason = Some("RuntimeException: down"),
      consecutiveFailures = 2, lastPrimaryProbeAt = Some(Instant.ofEpochMilli(1500)),
      nextPrimaryProbeAt = Some(Instant.ofEpochMilli(2000)), updatedAt = Instant.ofEpochMilli(3000),
      history = List(
        FallbackEvent(Instant.ofEpochMilli(1000), FallbackEvent.Enter, "down"),
        FallbackEvent(Instant.ofEpochMilli(1500), FallbackEvent.ProbeFailed, "still down")
      )
    ))
  }

  it should "default missing optional fields for a minimal (id-only) document" in {
    MongoFallbackStore.fromDocument(Document("_id" -> "Kino X")) shouldBe Some(FallbackState(
      cinema = "Kino X", active = false, fallbackSource = "Filmweb", fallbackRef = None, since = None, lastReason = None,
      consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = Instant.EPOCH, history = Nil
    ))
  }

  it should "drop a history entry that is not `<epoch millis>\t<event>\t<reason>`, keeping the others" in {
    val document = Document(
      "_id"     -> "Kino X",
      "history" -> BsonArray(BsonString("not-a-time\tENTER\tdown"), BsonString("garbage"), BsonString("1000\tENTER\tdown")))

    MongoFallbackStore.fromDocument(document).map(_.history) shouldBe
      Some(List(FallbackEvent(Instant.ofEpochMilli(1000), FallbackEvent.Enter, "down")))
  }

  "InMemoryFallbackStore.close" should "have nothing to release" in {
    new InMemoryFallbackStore().close()
  }

  private def roundTrip(s: FallbackState): Option[FallbackState] = {
    val set = tools.MongoUpdates.setEach(MongoFallbackStore.toDocument(s))
      .toBsonDocument(classOf[org.bson.BsonDocument], com.mongodb.MongoClientSettings.getDefaultCodecRegistry)
      .getDocument("$set")
    MongoFallbackStore.fromDocument(Document(set) + ("_id" -> s.cinema))
  }

  // Pure write→read round-trip with no Mongo: render the $set the write produces,
  // feed it back through fromDocument. Catches any field-name drift between the two
  // halves of the codec (a typo only a live Mongo would otherwise reveal).
  "MongoFallbackStore write→read" should "round-trip a state through its written $set + fromDocument" in {
    val s = state("Kino Praha", active = true)
    roundTrip(s) shouldBe Some(s)
  }

  // The run count a `FallbackAfter.FailedRuns` venue is judged on: dropped on write, a
  // 10-hourly venue would restart at zero after every worker restart and never fall back.
  it should "round-trip the separate failed runs of the current spell" in {
    val s = state("Kino Praha", active = false).copy(failedRuns = 2)
    roundTrip(s).map(_.failedRuns) shouldBe Some(2)
  }

  // The closure verdict reads how long the fallback has listed nothing; lost on a
  // write, every worker restart would start the evidence over.
  it should "round-trip the empty-fallback spell" in {
    val spell = FallbackState.EmptySpell(since = Instant.ofEpochMilli(4000), lastSeen = Instant.ofEpochMilli(9000))
    val s = state("Heimgarten Kino", active = false).copy(emptyFallback = Some(spell))
    roundTrip(s).flatMap(_.emptyFallback) shouldBe Some(spell)
  }

  // A second listing having dropped the venue is closure evidence, quoted with its answer.
  it should "round-trip the dropped-fallback spell with the answer it quotes" in {
    val spell = FallbackState.DroppedSpell(since = Instant.ofEpochMilli(4000), lastSeen = Instant.ofEpochMilli(9000),
      error = "HttpStatusException: HTTP 410 for GET https://www.sensacine.com/cines/cine/E0001/")
    val s = state("Cine Mota del Cuervo", active = false).copy(droppedFallback = Some(spell))
    roundTrip(s).flatMap(_.droppedFallback) shouldBe Some(spell)
  }
}
