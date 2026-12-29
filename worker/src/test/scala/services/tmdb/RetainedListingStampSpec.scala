package services.tmdb

import models.Multikino
import org.bson.BsonString
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{ListingRetention, ModelRead}
import services.identity.adapters.OneShowing
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer.titleNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** A write of the departed listings is stamped with its caller's one instant (CLAUDE.md, "Read once"): the rows it
 *  expires and the rows it writes carry the same `updatedAt`, never two reads of a clock a moment apart. */
class RetainedListingStampSpec extends AnyFlatSpec with Matchers {
  private def listing(title: String): Listing = ModelRead.corpus(Seq(Multikino -> Seq(OneShowing.of(Multikino, title))), titleNormalizer).head

  "a retained-listings write" should "stamp every row it expires and writes with the instant it is given" in {
    val documents = new tools.InMemoryStoreDocuments()
    val store     = new KeyedRetainedListingStore(documents) {}
    val (lalka, dune) = (listing("Lalka"), listing("Dune"))
    store.update(Seq(ListingRetention.Departed(lalka, 1000L)), Nil, 5000L)
    store.update(Seq(ListingRetention.Departed(dune, 2000L)), Seq(lalka.key), 9000L)
    def updatedAt(listing: Listing): Long =
      documents.find(Seq(new BsonString(models.ListingKey.serialised(listing.key)))).map(_.getInt64(MongoRetainedListingStore.Updated).getValue)
        .headOption.getOrElse(-1L)
    store.read().map(_.map(_.listing.key)) shouldBe Some(Seq(dune.key))
    thePoint { (updatedAt(lalka), updatedAt(dune)) shouldBe ((9000L, 9000L)) }
  }
}
