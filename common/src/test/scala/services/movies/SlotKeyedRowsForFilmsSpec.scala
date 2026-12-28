package services.movies

import models.FilmId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.jdk.CollectionConverters.*
import scala.concurrent.{Future, Promise}

class SlotKeyedRowsForFilmsSpec extends AnyFlatSpec with Matchers {

  private val films = (1 to 120).map(i => FilmId(f"film$i%03d")).toSet

  "SlotKeyed.rowsForFilmsChecked" should "ask for every piece of a page before any of them has answered" in {
    // Each piece is held open until every piece has been asked for: a read that waited on one
    // piece before asking for the next would never finish, and time out instead.
    val asked    = new java.util.concurrent.ConcurrentLinkedQueue[Seq[FilmId]]
    val answers  = new java.util.concurrent.ConcurrentLinkedQueue[(Promise[Seq[String]], Seq[FilmId])]
    val arrivals = new java.util.concurrent.atomic.AtomicInteger(0)
    val expected = (films.size + SlotKeyed.FilmsPerRead - 1) / SlotKeyed.FilmsPerRead
    val read = SlotKeyed.rowsForFilmsChecked[String](films, "test", _ => ()) { ids =>
      val promise = Promise[Seq[String]]()
      asked.add(ids)
      answers.add(promise -> ids)
      // exactly one arrival is the last, and every answer is queued before its arrival is counted
      if arrivals.incrementAndGet() == expected then answers.asScala.foreach { case (p, pieceIds) => p.success(pieceIds.map(_.value + "|slot")) }
      promise.future
    }
    val rows = read.required
    asked.size shouldBe expected
    asked.asScala.forall(_.size <= SlotKeyed.FilmsPerRead) shouldBe true
    rows.toSet shouldBe films.map(_.value + "|slot")
  }

  it should "report the whole read incomplete when any one piece fails" in {
    var warned = Option.empty[String]
    val read = SlotKeyed.rowsForFilmsChecked[String](films, "test", w => warned = Some(w)) { ids =>
      if ids.contains(FilmId("film060")) then Future.failed(new RuntimeException("mongo down")) else Future.successful(ids.map(_.value))
    }
    read shouldBe a[tools.ReadOutcome.Failed]
    warned.exists(_.contains("mongo down")) shouldBe true
  }

  it should "not read at all for no films" in {
    SlotKeyed.rowsForFilmsChecked[String](Set.empty, "test", _ => ())(_ => fail("read for no films")) shouldBe tools.ReadOutcome.Answered(Seq.empty)
  }
}
