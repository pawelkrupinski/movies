package services.config

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The env overrides' collection as a real server keeps them: written, read back whole, removed. */
class MongoOverrideDocumentsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  protected def databasePurpose: String = "env-overrides"

  "the override documents" should "read back what was put, in place of what was there, and none once removed" in {
    val documents = new MongoOverrideDocuments(isolated.freshCollection("overrides"))

    documents.readAll().get shouldBe Map.empty
    documents.put("KINOWO_A", "1").get
    documents.put("KINOWO_B", "2").get
    documents.put("KINOWO_A", "3").get
    documents.readAll().get shouldBe Map("KINOWO_A" -> "3", "KINOWO_B" -> "2")

    documents.remove("KINOWO_A").get
    documents.readAll().get shouldBe Map("KINOWO_B" -> "2")
  }
}
