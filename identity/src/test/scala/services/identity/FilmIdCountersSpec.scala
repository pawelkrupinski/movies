package services.identity

import tools.costs.MeasuresPerformance
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.concurrent.duration.DurationInt
import services.identity.IdSeeding.Film
import models.{FilmId, ListingKey}
import ratchets.testsupport.ThePoint.thePoint

/**
 * The persisted FilmId map's rules, as a value: injective both ways, append-only, and new films
 * numbered after every counter ever handed out, largest film first.
 */
class FilmIdCountersSpec extends AnyFlatSpec with Matchers {
  import org.bson.{BsonDocument, BsonInt64, BsonString}
  private def doc(id: org.bson.BsonValue, counter: org.bson.BsonValue) = new BsonDocument("_id", id).append("counter", counter)

  private def film(id: String, listings: Int) =
    Film(FilmId(id), (1 to listings).map(i => ListingKey.Native(s"venue$i", s"https://venue$i/$id", id): ListingKey).toSet)

  "additionsFor" should "number unmapped films from 1, largest first, ties by id" in {
    FilmIdCounters.empty.additionsFor(Seq(film("b", 2), film("a", 2), film("big", 5), film("a", 2))) shouldBe
      Seq(FilmIdCounter(FilmId("big"), 1), FilmIdCounter(FilmId("a"), 2), FilmIdCounter(FilmId("b"), 3))
  }

  it should "leave a mapped film where it is, however it has grown, and number new ones after the largest counter" in {
    val stored = FilmIdCounters.of(Seq(FilmIdCounter(FilmId("small|2020"), 1), FilmIdCounter(FilmId("gone|2019"), 7))).toOption.get
    stored.additionsFor(Seq(film("small|2020", 40), film("new", 1), film("newer", 3))) shouldBe
      Seq(FilmIdCounter(FilmId("newer"), 8), FilmIdCounter(FilmId("new"), 9))
    stored.covering(Seq(film("small|2020", 40), film("new", 1))).counterOf(FilmId("small|2020")) shouldBe Some(1L)
  }

  "a map" should "say how many entries it holds and the counter it hands out next" in {
    FilmIdCounters.of(Seq(FilmIdCounter(FilmId("a"), 4), FilmIdCounter(FilmId("b"), 9))).map(_.toString) shouldBe Right("FilmIdCounters(2 entries, next 10)")
    FilmIdCounters.empty.toString shouldBe "FilmIdCounters(0 entries, next 1)"
  }

  "of" should "refuse a map that is not injective both ways" in {
    FilmIdCounters.of(Seq(FilmIdCounter(FilmId("a"), 1), FilmIdCounter(FilmId("a"), 2))).isLeft shouldBe true
    FilmIdCounters.of(Seq(FilmIdCounter(FilmId("a"), 1), FilmIdCounter(FilmId("b"), 1))).isLeft shouldBe true
    FilmIdCounters.of(Seq(FilmIdCounter(FilmId("a"), 0))).isLeft shouldBe true
    FilmIdCounters.of(Seq(FilmIdCounter(FilmId("a"), 1), FilmIdCounter(FilmId("b"), 3))).map(_.nextCounter) shouldBe Right(4L)
  }

  "FilmIdMapping" should "append only what the map lacks, and refuse to plan over an unreadable or broken store" in {
    val store   = new InMemoryFilmIdCounterStore
    val mapping = new FilmIdMapping(store)
    mapping.plan(Seq(film("a", 1))).map(_._2) shouldBe Right(Seq(FilmIdCounter(FilmId("a"), 1)))
    store.allChecked().required shouldBe empty                                           // a plan writes nothing
    mapping.append(Seq(film("a", 1), film("b", 2))) shouldBe Right(2)
    mapping.append(Seq(film("a", 9), film("b", 2))) shouldBe Right(0)
    mapping.load().map(_.counterOf(FilmId("a"))) shouldBe Right(Some(2L))
    new FilmIdMapping(new FilmIdCounterStore {
      def allChecked() = tools.ReadOutcome.Failed(tools.ReadFailure.Thrown(new java.io.IOException("unreadable")))
      def insert(entries: Seq[FilmIdCounter]) = fail("must not write after a failed read")
    }).append(Seq(film("a", 1))).isLeft shouldBe true
  }

  "MongoFilmIdCounterStore.decode" should "skip an undecodable entry, keeping the others and the counter it holds" in {
    val decoded = MongoFilmIdCounterStore.decode(Seq(
      doc(new BsonString("belle|2013"), new BsonInt64(1)),
      doc(new BsonString("dune|2021"), new BsonString("two")),     // no counter to keep
      doc(new BsonInt64(7), new BsonInt64(9))))                     // its counter stays taken
    decoded.filterNot(_.filmId.value.startsWith(MongoFilmIdCounterStore.UndecodedPrefix)) shouldBe Seq(FilmIdCounter(FilmId("belle|2013"), 1))
    val map = FilmIdCounters.of(decoded).toOption.get
    thePoint {
      map.nextCounter shouldBe 10
      map.counterOf(FilmId("dune|2021")) shouldBe None
    }
  }

  it should "skip, not reserve, a counter below 1, which no map can hold" in {
    val decoded = MongoFilmIdCounterStore.decode(Seq(
      doc(new BsonString("belle|2013"), new BsonInt64(1)),
      doc(new BsonInt64(7), new BsonInt64(0)),                      // undecodable id, invalid counter
      doc(new BsonString("dune|2021"), new BsonInt64(-3))))         // a film id under an invalid counter
    withClue("one bad document must not fail the whole map again: ") {
      FilmIdCounters.of(decoded).map(_.entries) shouldBe Right(Seq(FilmIdCounter(FilmId("belle|2013"), 1)))
    }
  }

}

/** A projection asks `nextCounter` of every film it drafts (~2,250 US) over a map as large as the
 *  country's history: answered by a walk of the map each time, that was seconds of every projection. */
class FilmIdCountersCostSpec extends AnyFlatSpec with Matchers {
  private def manyCounters = FilmIdCounters.of((1 to 200000).map(i => FilmIdCounter(FilmId(s"f$i"), i.toLong))).toOption.get

  "nextCounter" should "be one past the highest counter held, on every ask" in {
    val counters = manyCounters
    counters.nextCounter shouldBe 200001L
    counters.nextCounter shouldBe 200001L
  }

  it should "be answered without walking the whole map on every ask" taggedAs MeasuresPerformance in {
    val counters = manyCounters
    // A walk per ask is 4e9 steps — tens of seconds of CPU; once, it is microseconds per ask.
    tools.costs.CpuMeter.fastest(runs = 1)((1 to 20000).foreach(_ => counters.nextCounter)) should be < 5.seconds
  }
}
