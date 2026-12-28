package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A billing naming a film by the works of two of its titles, one dash-parted piece each. */
class WorkMeasuresSpec extends AnyFlatSpec with Matchers {
  // DE Kamino's "Ecrire la vie - Writing Life": the French documentary's work and its English title's
  private val ernaux = Film("Écrire la vie - Annie Ernaux racontée par des lycéennes et des lycéens",
    alternativeTitles = Seq("Writing Life – Annie Ernaux Through the Eyes of High School Students", "Ernaux"))
  private def bills(raw: String, film: Film) = WorkMeasures.billsWorksOfTwoTitles(MeasuredListing(raw), film)

  "a billing" should "name the film by the works of two of its titles, in either order" in {
    bills("Ecrire la vie - Writing Life", ernaux) shouldBe true
    bills("Writing Life - Ecrire la vie", ernaux) shouldBe true
  }

  it should "not by one title's work alone, a piece of no word, or the one work twice" in {
    bills("Ecrire la vie - Ein Abend mit Annie Ernaux", ernaux) shouldBe false
    bills("Writing Life - !!!", ernaux) shouldBe false
    bills("!!! - Writing Life", ernaux) shouldBe false
    bills("Writing Life - Writing Life", ernaux) shouldBe false
  }
}
