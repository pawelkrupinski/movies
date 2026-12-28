package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import IdentityMeasures.{MissingListing, SamePersonMeasure}
import Measure.Category

/** How a listing's credits are read beside a film's: by search, by the venue's own text. */
class CreditMeasuresSpec extends AnyFlatSpec with Matchers {
  private val hope = Film("Hope", year = Some(2019), directors = Some(Seq("Maria Sødahl")))

  "a credit found by search" should "join credits of another script, or none comparable, and nothing else" in {
    CreditMeasures.creditedBySearch(Map("director" -> Category("different_script"))) shouldBe Map("director" -> SamePersonMeasure)
    CreditMeasures.creditedBySearch(Map("director" -> Category("incomparable"))) shouldBe Map("director" -> SamePersonMeasure)
    CreditMeasures.creditedBySearch(Map("director" -> Category("different"))) shouldBe Map("director" -> Category("different"))
    CreditMeasures.creditedBySearch(Map("title" -> Category("exact"))) shouldBe Map("title" -> Category("exact"))
  }

  "a credit the venue's text names" should "credit a film it names a director of, never a film crediting nobody" in {
    val missing = Map[String, Measure]("director" -> MissingListing)
    CreditMeasures.creditedByText(hope, Set("Maria Sødahl"), missing) shouldBe Map("director" -> SamePersonMeasure)
    CreditMeasures.creditedByText(hope.copy(directors = None), Set("Maria Sødahl"), missing) shouldBe missing
    CreditMeasures.textNamesItsDirector(_ == "Maria Sødahl", hope) shouldBe true
    CreditMeasures.textNamesItsDirector(_ => true, hope.copy(directors = None)) shouldBe false
  }

  "the directors the text names" should "be none for a listing crediting one, and keep a director the title names only in part" in {
    val carroll = Film("Infectious", directors = Some(Seq("Georgie Carroll")))
    val names: String => Boolean = _ == "Georgie Carroll"
    CreditMeasures.textNamedDirectors(MeasuredListing("Carroll Live"), names, Seq(carroll)) shouldBe Set("Georgie Carroll")
    CreditMeasures.textNamedDirectors(MeasuredListing("Nurse Georgie Carroll: Infectious"), names, Seq(carroll)) shouldBe empty
    CreditMeasures.textNamedDirectors(MeasuredListing("Carroll Live", directors = Seq("Jan Kowalski")), names, Seq(carroll)) shouldBe empty
  }
}
