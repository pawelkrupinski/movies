package tools

import kinowo.build.ExceptionTable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** THE ONE EXCEPTION TABLE's reader (project/ExceptionTable.scala; scripts/design-rules/exemptions.py is its Python twin):
 *  `kind key added why [limit]`, `#` and blank lines skipped, a row off its shape named by its line. */
class ExceptionTableSpec extends AnyFlatSpec with Matchers {

  private val File = "some-exceptions.tsv"

  "a limited table" should "read each row's five columns and the line it is on" in {
    val rows = ExceptionTable.parse(File, Seq("# comment", "", "class\ta.B\t2026-12-03\tstage: does a thing\t14", "root\tm.*\t2026-11-18\tcomposition root: wires\texempt"), limited = true)
    rows shouldBe Seq(
      ExceptionTable.Row("class", "a.B", "2026-12-03", "stage: does a thing", Some("14"), 3),
      ExceptionTable.Row("root", "m.*", "2026-11-18", "composition root: wires", Some("exempt"), 4))
  }

  "a presence table" should "read four columns and no limit" in {
    ExceptionTable.parse(File, Seq("table\tp.scala:O.t\t2026-11-22\tholds rows: read by X"), limited = false) shouldBe
      Seq(ExceptionTable.Row("table", "p.scala:O.t", "2026-11-22", "holds rows: read by X", None, 1))
  }

  "a row off its shape" should "be refused by the first line that breaks it, naming the file and the line" in {
    def refusal(line: String, limited: Boolean = true): String =
      (the[IllegalArgumentException] thrownBy ExceptionTable.parse(File, Seq("# ok", line), limited)).getMessage

    refusal("class\ta.B\t2026-12-03\twhy") should startWith("some-exceptions.tsv line 2: not `kind<TAB>key<TAB>added<TAB>why<TAB>limit`")
    refusal("class\ta.B\t2026-12-03\twhy\t3\textra") should startWith("some-exceptions.tsv line 2: not ")
    refusal("class\ta.B\tyesterday\twhy\t3") shouldBe "some-exceptions.tsv line 2: `yesterday` is no date (YYYY-MM-DD)"
    refusal("class\ta.B\t3\twhy\t2026-12-03") shouldBe "some-exceptions.tsv line 2: `3` is no date (YYYY-MM-DD)" // the old column order
    refusal("\ta.B\t2026-12-03\twhy\t3") shouldBe "some-exceptions.tsv line 2: no kind or no key"
    refusal("class\ta.B\t2026-12-03\t \t3") shouldBe "some-exceptions.tsv line 2: a.B has no why"
    refusal("table\ta.B\t2026-12-03\twhy\t3", limited = false) should startWith("some-exceptions.tsv line 2: not `kind<TAB>key<TAB>added<TAB>why`")
  }

  "read" should "keep the rows that hold their shape and say each line that does not, throwing nothing" in {
    val (rows, problems) = ExceptionTable.read(File, Seq("table\ta\t2026-11-22\twhy", "table\tb", "table\tc\tsoon\twhy"), limited = false)
    rows.map(_.key) shouldBe Seq("a")
    problems shouldBe Seq("some-exceptions.tsv line 2: not `kind<TAB>key<TAB>added<TAB>why`", "some-exceptions.tsv line 3: `soon` is no date (YYYY-MM-DD)")
  }
}
