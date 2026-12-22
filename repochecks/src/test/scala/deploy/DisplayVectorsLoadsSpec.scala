package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** [[DisplayVectorsReadSpec.loads]]: only a real load of a vector counts as reading it. */
class DisplayVectorsLoadsSpec extends AnyFlatSpec with Matchers {

  private val vector = "rating-score.json"

  "loads" should "count the loader call and the resource path of each client" in {
    DisplayVectorsReadSpec.loads(s"""let v = try SharedVectors.load("$vector", as: Vectors.self)""", vector) shouldBe true
    DisplayVectorsReadSpec.loads(s"""it.resolve("test/resources/$vector")""", vector) shouldBe true
    DisplayVectorsReadSpec.loads(s"""RepoFile.locate("test/resources/$vector")""", vector) shouldBe true
  }

  it should "not count a line comment, a doc comment or a block comment that names the vector" in {
    DisplayVectorsReadSpec.loads(s"""// reads "$vector"\nval x = 1""", vector) shouldBe false
    DisplayVectorsReadSpec.loads(s"""/// held to `test/resources/$vector`, "$vector"\nval x = 1""", vector) shouldBe false
    DisplayVectorsReadSpec.loads(s"""/** the "$vector" vectors\n * "test/resources/$vector" */\nval x = 1""", vector) shouldBe false
  }

  it should "not count a test title or another file that merely contains the name" in {
    DisplayVectorsReadSpec.loads(s""""the pill" should "read as $vector says" in {}""", vector) shouldBe false
    DisplayVectorsReadSpec.loads("""SharedVectors.load("other-rating-score.json")""", vector) shouldBe false
  }
}
