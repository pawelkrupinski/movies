package services

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The registry's lookups: each list of collections derived from it answers from the entries' own flags. */
class MongoCollectionsSpec extends AnyFlatSpec with Matchers {

  "apply" should "name the collection it does not find, so a typo in a caller is not read as an empty entry" in {
    MongoCollections("movies").database shouldBe CollectionDatabase.Corpus

    val refused = the[NoSuchElementException] thrownBy MongoCollections("not_a_collection")
    refused.getMessage shouldBe "collection not_a_collection is not registered in services.MongoCollections"
  }

  "the derived lists" should "each hold the entries whose flag they read, and nothing else" in {
    MongoCollections.mirrored.map(_.name) shouldBe MongoCollections.all.filter(_.mirrored.isDefined).map(_.name)
    MongoCollections.recorded shouldBe MongoCollections.all.filter(_.recorded).map(_.name).toSet
    MongoCollections.recorded should contain("movies")
    MongoCollections.recorded should not contain "enrichment_attempts"
  }

  "readByResolve" should "hold an input of the identity resolve and no state it merely keeps" in {
    val input = MongoCollections("cinema_scrapes")
    val state = MongoCollections("identity_model_families")
    input.readByResolve shouldBe true
    state.readByResolve shouldBe false

    MongoCollections.readByResolve should contain(input.name)
    MongoCollections.readByResolve should not contain state.name
  }

  "capturedForDrift" should "leave out an input the drift check cannot resolve over, with the entry's own reason" in {
    val uncaptured = MongoCollections("cinema_scrapes")
    uncaptured.resolve.collect { case ResolveRole.Input(_, why) => why.isDefined } shouldBe Some(true)

    MongoCollections.capturedForDrift should not contain uncaptured.name
    MongoCollections.capturedForDrift.subsetOf(MongoCollections.readByResolve) shouldBe true
  }

  "in" should "hold the collections of one database" in {
    MongoCollections.in(CollectionDatabase.Corpus) should contain("movies")
    MongoCollections.in(CollectionDatabase.Corpus) should not contain "facebook_fetches"
    MongoCollections.in(CollectionDatabase.Fleet) should contain("facebook_fetches")
  }
}
