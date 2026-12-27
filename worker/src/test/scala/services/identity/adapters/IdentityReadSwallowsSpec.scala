package services.identity
package adapters

import models.{ListingKey, MovieRecord, Tmdb, TmdbId}
import org.bson.{BsonDocument, BsonInt64, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identityprojection.ProjectionDrafter, services.tmdb.{HistoryEntry, MongoPendingListingStore, MongoRetainedListingStore, RetainedListingStore}

/** What the identity adapters read and could not use -- a stored listing that no longer decodes, a film's TMDB details
 *  that failed -- each left out: the read gives less than the store holds. */
class IdentityReadSwallowsSpec extends AnyFlatSpec with Matchers {

  private val undecodable = new BsonDocument("not", new BsonString("a listing"))

  "a pending listing whose ready version no longer decodes" should "read as not ready" in {
    val doc = new BsonDocument("_id", new BsonString(ListingKey.serialised(ListingKey.Native("venue", "page", "Raw"))))
      .append("since", new BsonInt64(1L)).append("ready", undecodable)
    MongoPendingListingStore.pendingOf(doc).flatMap(_.ready) shouldBe None
  }

  "a retained listing that no longer decodes" should "be left out" in {
    MongoRetainedListingStore.departedOf(new BsonDocument("listing", undecodable)) shouldBe None
  }

  "a history entry whose listing no longer decodes" should "be left out" in {
    val entry = HistoryEntry(HistoryEntry.Listing, "listing-1", 1L, None, Some(undecodable), "build")
    RetainedListingStore.fromHistory(Seq(entry)) shouldBe empty
  }

  "a film whose TMDB details fail" should "be drafted without them" in {
    val draft  = FilmDraft(1L, None, Nil, MovieRecord(tmdbId = Some(TmdbId(42))), "anchor")
    val drafted = ProjectionDrafter.detailed(Seq(draft), (_, _) => throw new IllegalStateException("TMDB down"))
    drafted shouldBe Seq(draft)
    drafted.head.record.data.contains(Tmdb) shouldBe false
  }
}
