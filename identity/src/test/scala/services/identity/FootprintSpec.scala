package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

class FootprintSpec extends AnyFlatSpec with Matchers {
  private def fresh(n: Int): Seq[AnyRef] = (0 until n).map(i => new String(s"held-$i".toCharArray))

  "instancesBeside" should "count what the roots hold beyond the others, wherever a collection has moved them" in {
    val shared = fresh(50)
    val extra  = fresh(7)
    val before = Footprint.instancesBeside(shared ++ extra, shared, classOf[String])
    (1 to 3).foreach(_ => System.gc())
    thePoint {
      Footprint.instancesBeside(shared ++ extra, shared, classOf[String]) shouldBe 7
      before shouldBe 7
    }
  }
}
