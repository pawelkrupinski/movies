package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

/** [[HtmlScripts]] is the script-element regex the rating readers used, found by `indexOf` instead:
 *  it must match exactly what that regex matched, and do it in one pass over the page. */
class HtmlScriptsSpec extends AnyFlatSpec with Matchers {

  /** What the readers matched before, kept as the reference. */
  private val Reference = """(?is)<script\b([^>]*)>(.*?)</script\s*>""".r
  private def byReference(html: String): Seq[HtmlScripts.Script] =
    Reference.findAllMatchIn(html).map(m => HtmlScripts.Script(m.group(1), m.group(2))).toSeq
  private def scanned(html: String): Seq[HtmlScripts.Script] = HtmlScripts.all(html).toSeq

  "the script scan" should "read every script element's attributes and body, in page order" in {
    val html = """<p>x</p><script>a</script><SCRIPT type="t">b</ScRiPt ><script
                 |id='i'>c</script
                 |>tail""".stripMargin
    scanned(html) shouldBe Seq(HtmlScripts.Script("", "a"), HtmlScripts.Script(""" type="t"""", "b"), HtmlScripts.Script("\nid='i'", "c"))
  }

  it should "match the regex on its edge cases" in {
    Seq(
      "", "<", "<script", "<script>", "<script>no close", "<scripts>x</script>", "<script_>x</script>", "<script1>x</script>",
      "<script-x>y</script>", "<script>a</scriptx>b</script>", "<script>a</script/>b</script>", "<script>a</ script>b</script>",
      "<script>a<script>b</script>c</script>", "<script a='>'>b</script>", "<<script>>x<</script>>", "<script>x</script\t\r\n>",
      "<script>x</script >y</script>", "<scrİpt>x</script>", "<ſcript>x</script>", "<script>x</ſcript>y</SCRIPT>",
      "text<script>1</script>text<script>2</script>", "<script/>x</script>", "<script\n>x</script>"
    ).foreach(html => withClue(s"[$html] ")(scanned(html) shouldBe byReference(html)))
  }

  it should "match the regex either side of every character class the name's boundary reads" in {
    "azAZ09_`{@[/:".foreach(c => Seq(s"<script$c>x</script>", s"<SCRIPT$c>x</SCRIPT>").foreach { html =>
      withClue(s"[$html] ")(scanned(html) shouldBe byReference(html))
    })
  }

  it should "match the regex on random pages built from its own pieces" in {
    val pieces = Seq("<", ">", "/", "script", "SCRIPT", "Script", " ", "\n", "\t", "a", "_", "1", "-", "'", "\"", "</script>", "<script>",
      "</script ", "type=x", " ")
    val random = new Random(20261001L)
    (1 to 5000).foreach { _ =>
      val html = Seq.fill(random.nextInt(24))(pieces(random.nextInt(pieces.size))).mkString
      withClue(s"[$html] ")(scanned(html) shouldBe byReference(html))
    }
  }

  "a script" should "equal one of the same attributes and body, however it was cut from the page" in {
    val cut = scanned("<b><script a>body</script>").head
    cut shouldBe HtmlScripts.Script(" a", "body")
    cut.hashCode shouldBe HtmlScripts.Script(" a", "body").hashCode
    cut should not be HtmlScripts.Script(" a", "other")
    cut should not be HtmlScripts.Script(" b", "body")
    cut.equals("not a script") shouldBe false
    cut.toString shouldBe "Script( a, body)"
    cut.attributes shouldBe " a"
    cut.body shouldBe "body"
  }

  "the scan iterator" should "report whether a script remains and refuse a further one" in {
    val scripts = HtmlScripts.all("<script>a</script><script>b</script>")
    scripts.hasNext shouldBe true
    scripts.next() shouldBe HtmlScripts.Script("", "a")
    scripts.hasNext shouldBe true
    scripts.next() shouldBe HtmlScripts.Script("", "b")
    scripts.hasNext shouldBe false
    the[NoSuchElementException] thrownBy scripts.next() should have message "no further script"
  }
}
