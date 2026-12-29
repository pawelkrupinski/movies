package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The stage works a season broadcast is billed by: the names each goes by, and what a title search asks for each. */
class StageWorksSpec extends AnyFlatSpec with Matchers {
  private val nutcracker = StageWorkId("W1")
  private val carmen     = StageWorkId("W2")

  "a table of works" should "name the works a title piece's key names, none for a key it does not know" in {
    val table = new StageWorks(Map("nutcracker" -> Set(nutcracker)), Map(nutcracker -> "The Nutcracker"))
    table.named("nutcracker") shouldBe Set(nutcracker)
    table.named("swan lake") shouldBe empty
  }

  it should "count the works it gives an English name, and read none as a dance until told" in {
    val table = new StageWorks(Map.empty, Map(nutcracker -> "The Nutcracker", carmen -> "Carmen"))
    table.size shouldBe 2
    table.dance(nutcracker) shouldBe false
    table.withDances(Set(nutcracker)).dance(nutcracker) shouldBe true
    table.withDances(Set(nutcracker)).dance(carmen) shouldBe false
  }

  "a work's search names" should "be its English one alone when it goes by no other" in {
    new StageWorks(Map.empty, Map(nutcracker -> "The Nutcracker")).searchNames(nutcracker) shouldBe Seq("The Nutcracker")
    new StageWorks(Map.empty, Map.empty).searchNames(nutcracker) shouldBe empty
  }

  it should "add each other Latin name sharing a word with the English one, one per spelling" in {
    val table = new StageWorks(Map.empty, Map(nutcracker -> "The Nutcracker"),
      Map(nutcracker -> Seq("Der Nutcracker Suite", "the nutcracker", "Щелкунчик", "Escamillo", "Nutcracker Щелкунчик")))
    table.searchNames(nutcracker) shouldBe Seq("The Nutcracker", "Der Nutcracker Suite")
  }

  it should "share a word of four letters, and never add a name of no letter" in {
    val swanLake = StageWorkId("W3")
    val table = new StageWorks(Map.empty, Map(swanLake -> "Swan Lake", carmen -> "1812 Overture"),
      Map(swanLake -> Seq("Der Swan Ballett"), carmen -> Seq("1812", "1812!")))
    table.searchNames(swanLake) shouldBe Seq("Swan Lake", "Der Swan Ballett")
    table.searchNames(carmen) shouldBe Seq("1812 Overture")
  }
}
