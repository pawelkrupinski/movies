package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The small values a film record repeats, each handed out as ONE shared instance: equal values come back as the same object. */
class RecordValuesSpec extends AnyFlatSpec with Matchers {

  "a number" should "be shared from 0 up to the table's last, 2199" in {
    for n <- Seq(0, 1, 2199) do {
      val shared = RecordValues.number(Some(n))
      shared shouldBe Some(n)
      (RecordValues.number(Some(n)) eq shared) shouldBe true
      (shared eq Some(n)) shouldBe false
    }
  }

  it should "come back as it is past the table, below zero and missing" in {
    for n <- Seq(-1, 2200, 5000) do {
      val input = Some(n)
      (RecordValues.number(input) eq input) shouldBe true
    }
    RecordValues.number(None) shouldBe None
  }

  "a sole known country" should "be the one shared list" in {
    val shared = RecordValues.countriesOf(Seq("PL"))
    shared shouldBe Some(Seq("PL"))
    (RecordValues.countriesOf(Seq("PL")) eq shared) shouldBe true
  }

  "a sole unknown code" should "come back as the list it came in" in {
    val codes = Seq("XX1")
    RecordValues.countriesOf(codes).map(_ eq codes) shouldBe Some(true)
  }

  "several countries" should "keep their order, each known code its shared string" in {
    val germany = new String("DE")
    val countries = RecordValues.countriesOf(Seq(germany, "XX1", "PL"))
    countries shouldBe Some(Seq("DE", "XX1", "PL"))
    countries.flatMap(_.headOption).map(_ eq germany) shouldBe Some(false)
    countries.flatMap(_.headOption).map(_ eq RecordValues.countriesOf(Seq(new String("DE"), "PL")).flatMap(_.headOption).getOrElse("")) shouldBe Some(true)
  }

  "a language" should "be the shared code, and an unlisted one interned" in {
    val shared = RecordValues.language(new String("pl"))
    shared shouldBe Some("pl")
    (RecordValues.language(new String("pl")) eq shared) shouldBe true
    RecordValues.language(new String("qqz")).map(_ eq "qqz".intern) shouldBe Some(true)
  }
}
