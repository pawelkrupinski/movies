package services.review

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.concurrent.Await

/** A country with no mirror to read answers every review read with nothing; `offThread` runs a read on a thread of its own. */
class ReviewSourceEmptySpec extends AnyFlatSpec with Matchers {

  "The empty source" should "answer every read with nothing" in {
    val source = ReviewSource.empty
    source.decisions(DecisionScope.Every) shouldBe Nil
    source.slots(Seq("k")) shouldBe Map.empty
    source.updatedSince(Instant.EPOCH) shouldBe Map.empty
    source.venuePages(Seq("https://venue.example/film")) shouldBe Map.empty
    source.feeds(Seq("Kino" -> "FILM")) shouldBe Map.empty
    source.films(Seq(TmdbId(1))) shouldBe Map.empty
    source.filmRecords(Seq(TmdbId(1))) shouldBe Map.empty
    source.filmLinks(Seq(FilmRef.tmdb(TmdbId(1)))) shouldBe Nil
    source.traces(Seq("k")) shouldBe Map.empty
    source.served() shouldBe Map.empty
  }

  "offThread" should "run its read on another thread and answer its value" in {
    val caller = Thread.currentThread
    Await.result(ReviewSource.offThread(Thread.currentThread), tools.SpecTimeouts.Io) should not be caller
  }

  "A venue's facts" should "be empty only when it said nothing" in {
    VenueFacts().isEmpty shouldBe true
    VenueFacts(runtime = Some(90)).isEmpty shouldBe false
  }

  "A feed's numeric catalogue id" should "read as its digits, and a non-text, non-number one as none" in {
    val ids = new org.bson.BsonDocument("bilety24", new org.bson.BsonInt64(165208L)).append("flag", org.bson.BsonBoolean.TRUE)
    ListingFeed.of(ids, 1, None, None, None).catalogueIds shouldBe
      Seq(services.identity.vocabulary.CatalogueId("bilety24", "165208"))
  }
}
