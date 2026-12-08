package services.agreementasks

import org.bson.{BsonDocument, BsonString}
import org.mongodb.scala.bson.BsonArray
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CatalogueId, CatalogueQuestion}
import services.tmdb.QuestionPolicies

/** How long a catalogue answer is kept, decided from the question and the document held, no store. */
class CatalogueAnswerStoreAgeSpec extends AnyFlatSpec with Matchers {
  private val ask     = CatalogueQuestion.Id(CatalogueId("letterboxd", "lalka"))
  private val mapped  = new BsonDocument("hits", BsonArray.fromIterable(Seq(new BsonDocument("via", BsonString("wikidata")))))
  private val unmapped = new BsonDocument("hits", BsonArray.fromIterable(Seq.empty[BsonDocument]))

  "CatalogueAnswerStore.ageOf" should "keep a page's links for the page age whatever is held" in {
    CatalogueAnswerStore.ageOf(CatalogueQuestion.Page("https://example.org/film"), Some(mapped)) shouldBe QuestionPolicies.CataloguePageAge
  }

  it should "keep a mapping found for the mapped age, and one found on no item, or not asked yet, for the unmapped age" in {
    CatalogueAnswerStore.ageOf(ask, Some(mapped)) shouldBe QuestionPolicies.CatalogueMappedAge
    CatalogueAnswerStore.ageOf(ask, Some(unmapped)) shouldBe QuestionPolicies.CatalogueUnmappedAge
    CatalogueAnswerStore.ageOf(ask, None) shouldBe QuestionPolicies.CatalogueUnmappedAge
  }
}

class AgreementCatalogueQuestionsSplitSpec extends AnyFlatSpec with Matchers {
  "AgreementCatalogueQuestions.idsAndPages" should "split ids to map from pages to read, each in order" in {
    val a = CatalogueId("letterboxd", "a"); val b = CatalogueId("imdb", "b")
    AgreementCatalogueQuestions.idsAndPages(Seq(CatalogueQuestion.Id(a), CatalogueQuestion.Page("u1"), CatalogueQuestion.Id(b), CatalogueQuestion.Page("u2"))) shouldBe
      ((Seq(a, b), Seq("u1", "u2")))
    AgreementCatalogueQuestions.idsAndPages(Nil) shouldBe ((Nil, Nil))
  }
}
