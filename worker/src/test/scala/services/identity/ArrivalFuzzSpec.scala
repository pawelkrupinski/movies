package services.identity

import java.nio.file.Path

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** [[ArrivalFuzz]]: the smallest A -> B -> A witness of a lattice, and the generator finding a known flip again from an
 *  invented sibling (flip-analysis N3's back-test). */
class ArrivalFuzzSpec extends AnyFlatSpec with Matchers {

  "The smallest witness" should "be the A -> B -> A with the fewest listings in its last population" in {
    // three listings, the take of listing 0 by mask: {0} a, {0,1} b, {0,1,2} a, {0,2} b, {0,2}<{0,1,2}: no return there
    val takes = Map(1 -> "a", 3 -> "b", 7 -> "a", 5 -> "a")
    ArrivalFuzz.smallestWitness(3, 0, takes.get) shouldBe Some(Seq(1 -> "a", 3 -> "b", 7 -> "a"))
    ArrivalFuzz.smallestWitness(3, 0, Map(1 -> "a", 3 -> "b", 7 -> "b").get) shouldBe None
  }

  // DE Astor "Die Unbestechlichen" (backlog 2026-12-12): the bare billing goes 891 -> 117 -> 891 as Hamm's decorated
  // namesake, then ZOO's credited 1976 billing arrive. With ZOO's billing taken out the slice holds no flip; the
  // credited-year template invents it again.
  "An invented sibling" should "find Astor's flip again once the billing that made it is taken out" in {
    val root   = Path.of("test", "resources", "fixtures")
    val astor  = root.resolve("drift-slices/de/astor-grand-cinema-die-unbestechlichen-08fe5f0f")
    val (found, _, _) = new ArrivalFuzz.Corpus(ArrivalFuzz.sliceDirs(root)).fuzz(astor, drop = Set("ZOO PALAST Berlin | Die Unbestechlichen"))
    val flips = found.filter(f => f.listing == "Astor Grand Cinema | Die Unbestechlichen" && f.stage == "model")
    flips.map(_.sibling) should contain("year<Die Unbestechlichen [1976]>")
    flips.find(_.sibling.startsWith("year<")).map(_.witness.split(" -> ").map(_.takeWhile(_ != '@')).toSeq) shouldBe
      Some(Seq("tmdb:891", "tmdb:117", "tmdb:891"))
  }
}
