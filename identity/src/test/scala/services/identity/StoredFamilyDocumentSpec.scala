package services.identity

import models.{ListingKey, TmdbId}
import org.bson.{BsonArray, BsonDocument, BsonInt32, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.ResolverDecision
import ratchets.testsupport.ThePoint.thePoint

/** A stored family's document, written and read as [[MongoIdentityModelStore]] keeps it: a decision's members in the order
 *  the model decided them, the codec writing what [[MongoIdentityModelStore.encode]] does, and the fields a later build adds
 *  to a family, its `reads` or a node skipped by an earlier one. */
class StoredFamilyDocumentSpec extends AnyFlatSpec with Matchers {
  private val early: ListingKey = ListingKey.Published("Venue A", "Film A", None, Nil)
  private val late: ListingKey  = ListingKey.Published("Venue B", "Film B", None, Nil)

  private def familyDecidedAs(members: Seq[ListingKey]): StoredFamily = {
    val listings: Set[ListingKey] = Set(early, late)
    StoredFamily(StoredFamily.idOf(listings), IdentityResolver.RegionFamily(listings,
      Seq(ResolverDecision(members, Some(TmdbId(7)), 0.9, ResolverDecision.Basis.OwnMatch, Seq("own"))()), Set("film a"), Set.empty, Set(TmdbId(7)),
      CorpusContext.Reads(Set("film a"), Set.empty, Set.empty, Set.empty, Set(TmdbId(7)), Set.empty),
      Map(early -> "node-a", late -> "node-b")), digest = 5L)
  }

  "a family's document" should "keep a decision's members in the order they were decided when that is not the listing order" in {
    val descending = familyDecidedAs(Seq(early, late).sorted(using ListingKey.ordering.reverse))
    val decoded    = MongoIdentityModelStore.decode(MongoIdentityModelStore.encode(descending))
    thePoint { decoded.family.decisions.map(_.members) shouldBe descending.family.decisions.map(_.members) }
  }

  it should "keep the title forms and the members digest a title-rule change reads, when the family has them" in {
    val titled  = familyDecidedAs(Seq(early, late)).copy(titles = Some(TitleFormInputs(Set("a", "b"), Set("c"))), members = Some(99L))
    val decoded = MongoIdentityModelStore.decode(MongoIdentityModelStore.encode(titled))
    thePoint { (decoded.titles, decoded.members) shouldBe ((titled.titles, titled.members)) }
  }

  it should "be written by the codec as the store writes it" in {
    val family  = familyDecidedAs(Seq(early, late))
    val written = new BsonDocument()
    MongoIdentityModelStore.StoredFamilyCodec.encode(new org.bson.BsonDocumentWriter(written), family, org.bson.codecs.EncoderContext.builder().build())
    thePoint { written shouldBe MongoIdentityModelStore.encode(family) }
  }

  it should "read past the fields of its `reads` and of a node that this build does not know" in {
    val family   = familyDecidedAs(Seq(early, late))
    val document = MongoIdentityModelStore.encode(family)
    document.getDocument("reads").append("futureRead", BsonString("later"))
    document.getArray("nodes").getValues.forEach(_.asDocument.append("future", BsonInt32(1)): Unit)
    document.append("futureField", new BsonArray())
    thePoint { MongoIdentityModelStore.decode(document) shouldBe family }
  }
}
