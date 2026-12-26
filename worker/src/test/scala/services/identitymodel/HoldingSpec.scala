package services.identitymodel

import java.time.Duration

import models.{CinemaMovie, Helios, Movie, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.Question
import services.identitymodel.ModelInputGate.Held
import services.movies.SingleCountryNormalizer
import services.tmdb.PendingListingStore.Pending
import tools.ThePoint.thePoint

/** How the input gate's held listings move, decided over the values read: no store, readiness, clock or gate. */
class HoldingSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private def listing(n: Int): Listing =
    Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None, Some(s"https://example.org/helios/$n"), None, Nil, Nil, Nil), normalizer)
  private val first  = Question.FilmRecord(TmdbId(1))
  private val second = Question.FilmRecord(TmdbId(2))

  "a first hold" should "ask every question, log the hold and write its row" in {
    val step = Holding.hold(None, "Helios", listing(1), None, Set(first, second), now = 500L)
    step.held shouldBe Held("Helios", listing(1), None, Set(first, second), 500L)
    step.ask shouldBe Some(listing(1) -> Set(first, second))
    step.log.exists(_.contains("holds no version of it")) shouldBe true
    step.row shouldBe Some(Pending(listing(1).key, None, 500L))
  }

  "a hold of a listing held alike" should "ask only the questions its answers led to, keep its start and write nothing" in {
    val was  = Held("Helios", listing(1), None, Set(first), 100L)
    val step = Holding.hold(Some(was), "Helios", listing(1), None, Set(first, second), now = 500L)
    step.held.since shouldBe 100L
    step.ask shouldBe Some(listing(1) -> Set(second))
    step.log shouldBe None
    step.row shouldBe None
  }

  it should "ask nothing when no question was added" in {
    val was = Held("Helios", listing(1), None, Set(first), 100L)
    Holding.hold(Some(was), "Helios", listing(1), None, Set(first), now = 500L).ask shouldBe None
  }

  "a hold the model reads another version over" should "write its row when what the model reads moved" in {
    val was  = Held("Helios", listing(1), Some(listing(2)), Set(first), 100L)
    val step = Holding.hold(Some(was), "Helios", listing(1), Some(listing(3)), Set(first), now = 500L)
    step.held.ready shouldBe Some(listing(2))
    step.row shouldBe None
  }

  "a venue's scrape" should "let go the held listings it no longer bills" in {
    val held = Seq(Held("Helios", listing(1), None, Set(first), 0L), Held("Helios", listing(2), None, Set(first), 0L), Held("Other", listing(3), None, Set(first), 0L))
    Holding.gone(held, Seq("Helios" -> Seq(listing(1)))) shouldBe Seq(listing(2).key)
  }

  "a promotion" should "keep a listing waiting, moving its hold to the questions it waits on now, and ask the ones led to" in {
    val held = Held("Helios", listing(1), None, Set(first), 0L)
    val step = Holding.promotion(held, Set(first, second), hold = Holding.Wait.InTime, now = 9000L)
    step shouldBe Holding.Waiting(held, Set(first, second))
    val waiting = step.asInstanceOf[Holding.Waiting]
    thePoint {
      waiting.led shouldBe Some(Set(second))
      waiting.moved shouldBe Some(held.copy(waits = Set(first, second)))
    }
  }

  it should "leave a hold on the same questions as it is" in {
    val held    = Held("Helios", listing(1), None, Set(first), 0L)
    val waiting = Holding.Waiting(held, Set(first))
    (waiting.led, waiting.moved) shouldBe (None, None)
  }

  it should "take in a listing nothing is awaited of, with how long it waited and its stand-in" in {
    val held = Held("Helios", listing(1), Some(listing(2)), Set(first), 1000L)
    Holding.promotion(held, Set.empty, hold = Holding.Wait.Overdue, now = 4000L) shouldBe
      Holding.TakenIn(Holding.Promoted(listing(1), late = true, heldSeconds = 3.0), Some(listing(2).key))
  }

  "the promoted listings" should "be told apart by whether the bound took them in" in {
    Holding.reported(Seq(Holding.Promoted(listing(1), late = false, 1.0), Holding.Promoted(listing(2), late = true, 9.0))) shouldBe
      Holding.Reported(Seq(1.0), Seq(9.0))
  }

  "the bound's warning" should "name each listing taken in past it, so the alert's reader can find them" in {
    val line = Holding.boundedLine(Seq(Holding.Promoted(listing(2), late = true, 9.4)), "10 min")
    line should startWith("identity model: 1 held listing(s) taken in past the 10 min bound: ")
    line should include(ModelInputGate.described(listing(2).key))
    line should include("(9s)")
  }

  it should "name the first 20 and count the rest" in {
    val line = Holding.boundedLine((1 to 22).map(i => Holding.Promoted(listing(i), late = true, 1.0)), "10 min")
    line should endWith("; and 2 more")
  }

  "a take-up of a held row" should "take in a listing nothing is awaited of, counting its wait at boot" in {
    val row = Pending(listing(1).key, None, 1000L)
    Holding.resumed(listing(1), row, Set.empty, hold = Holding.Wait.InTime, now = 61000L) shouldBe
      Holding.Resumed(Some(listing(1)), Some(listing(1).key), Some(60.0), None, None)
  }

  it should "count a listing held past the bound as bounded, not promoted" in {
    val row = Pending(listing(1).key, None, 1000L)
    Holding.resumed(listing(1), row, Set.empty, hold = Holding.Wait.Overdue, now = 61000L) shouldBe
      Holding.Resumed(Some(listing(1)), Some(listing(1).key), None, Some(60.0), None)
  }

  it should "hold a listing still waiting, the model reading its last ready version" in {
    val row  = Pending(listing(1).key, Some(listing(2)), 1000L)
    val step = Holding.resumed(listing(1), row, Set(first), hold = Holding.Wait.InTime, now = 61000L)
    step.listing shouldBe Some(listing(2))
    step.released shouldBe None
    step.hold shouldBe Some(Held(listing(1).venue, listing(1), Some(listing(2)), Set(first), 1000L))
  }

  "a past-the-bound wait" should "be judged by the hold's start" in {
    Holding.overdue(since = 0L, now = 60000L, Duration.ofMinutes(1)) shouldBe Holding.Wait.Overdue
    Holding.overdue(since = 1L, now = 60000L, Duration.ofMinutes(1)) shouldBe Holding.Wait.InTime
  }

  "a write of the held listings" should "add every key that failed before, as the gate holds it now" in {
    val heldNow = Held("Helios", listing(2), None, Set(first), 7L)
    val write   = Holding.write(Seq(Pending(listing(1).key, None, 1L)), Seq(listing(4).key), Set(listing(2).key, listing(3).key, listing(1).key),
      key => Option.when(key == listing(2).key)(heldNow))
    write.rows shouldBe Seq(Pending(listing(1).key, None, 1L), Pending(listing(2).key, None, 7L))
    write.gone shouldBe Seq(listing(4).key, listing(3).key)
  }

  "the keys not written" should "clear on a write that went through and grow on one that failed" in {
    val write = Holding.Write(Seq(Pending(listing(1).key, None, 1L)), Seq(listing(2).key))
    val before = Set(listing(3).key)
    Holding.unwrittenAfter(before, write, sent = Holding.Sent.Went) shouldBe Set.empty
    Holding.unwrittenAfter(before, write, sent = Holding.Sent.Failed) shouldBe Set(listing(1).key, listing(2).key, listing(3).key)
  }

  "the hold's log line" should "name the first three questions sorted, and say what the model keeps" in {
    val fourth = Question.Record(TmdbId(4))
    val third  = Question.Record(TmdbId(3))
    val second = Question.Record(TmdbId(2))
    val first  = Question.Record(TmdbId(1))
    val ids    = Seq(fourth, third, second, first).flatMap(_.id).sorted
    ids.size shouldBe 4
    val fresh  = Holding.hold(None, "Helios", listing(1), None, Set(fourth, third, second, first), now = 0L).log
    fresh shouldBe Some(s"identity model: held ${ModelInputGate.described(listing(1).key)} on 4 question(s) of its own " +
      s"(${ids.take(3).mkString(", ")}); the model holds no version of it")
    Holding.hold(None, "Helios", listing(1), Some(listing(2)), Set(first), now = 0L).log shouldBe
      Some(s"identity model: held ${ModelInputGate.described(listing(1).key)} on 1 question(s) of its own " +
        s"(${first.id.get}); the model keeps the version it holds")
  }

  "the bound's warning at the cap" should "name exactly 20 and add no count of the rest" in {
    val promoted = (1 to 20).map(i => Holding.Promoted(listing(i), late = true, 1.0))
    val line     = Holding.boundedLine(promoted, "10 min")
    line shouldBe s"identity model: 20 held listing(s) taken in past the 10 min bound: " +
      promoted.map(p => s"${ModelInputGate.described(p.listing.key)} (1s)").mkString("; ")
    Holding.boundedLine(promoted :+ Holding.Promoted(listing(21), late = true, 1.0), "10 min") should endWith("(1s); and 1 more")
  }

  "the rows of a take-up" should "release only the keys its present listings no longer bill" in {
    val rows = Seq(Pending(listing(1).key, None, 1L), Pending(listing(2).key, None, 1L))
    Holding.unbilled(rows, Set(listing(1).key)) shouldBe Seq(listing(2).key)
  }
}
