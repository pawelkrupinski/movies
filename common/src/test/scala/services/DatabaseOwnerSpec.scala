package services

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The claim's decision over the stamp it read: the integration spec holds the insert-then-read against Mongo. */
class DatabaseOwnerSpec extends AnyFlatSpec with Matchers {

  "DatabaseOwner.refusal" should "refuse only another country's stamp, naming it and the database the country should use" in {
    DatabaseOwner.refusal("kinowo", Country.Poland, None) shouldBe None
    DatabaseOwner.refusal("kinowo", Country.Poland, Some(Country.Poland.code)) shouldBe None
    val refused = DatabaseOwner.refusal("kinowo", Country.Germany, Some(Country.Poland.code))
    refused.map(_.getMessage).getOrElse("") should (include(s"belongs to country '${Country.Poland.code}'") and include(Country.Germany.mongoDb))
  }
}
