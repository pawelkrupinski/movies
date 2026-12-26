package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** The wire-DTO reading blocks of [[WireReads]], each over a body that has the field, lacks it, holds it null and holds it as another type. */
class WireReadsSpec extends AnyFlatSpec with Matchers {

  private val body = Json.parse(
    """{"s":"x","n":4,"nul":null,"o":{"a":1},"ints":[1,2],"mixed":[1,"b",3],"names":[{"name":"Dramat"},"Comedy",{"name":""},{"x":1}],
      |"objs":[{"name":"A"},"B",{"name":" "},{"name":""}],"csv":"Joel Coen, Ethan Coen ,, ","tags":["  a ","","b"," "],"one":"  solo ",
      |"deep":{"list":[1,2],"text":"  t "},"blank":"   ","pairs":{"k":1,"j":"x","i":2},"nest":{"a":{"id":1},"b":{"id":2},"id":3}}""".stripMargin)

  private def read[A](reads: Reads[A], js: JsValue = body): A = js.as(using reads)

  "lenient" should "read a field as the type, or None when absent, null or another type" in {
    read(WireReads.lenient[String]("s")) shouldBe Some("x")
    read(WireReads.lenient[String]("missing")) shouldBe None
    read(WireReads.lenient[String]("nul")) shouldBe None
    read(WireReads.lenient[String]("n")) shouldBe None
  }

  "lenientObject" should "read only an object field" in {
    read(WireReads.lenientObject[JsObject]("o")) shouldBe Some(Json.obj("a" -> 1))
    read(WireReads.lenientObject[JsValue]("s")) shouldBe None
    read(WireReads.lenientObject[JsValue]("ints")) shouldBe None
    read(WireReads.lenientObject[JsValue]("nul")) shouldBe None
    read(WireReads.lenientObject[JsValue]("missing")) shouldBe None
  }

  "lenientAt" should "read a nested value, None when any step is missing or another type" in {
    read(WireReads.lenientAt[Int](__ \ "o" \ "a")) shouldBe Some(1)
    read(WireReads.lenientAt[Int](__ \ "o" \ "zz")) shouldBe None
    read(WireReads.lenientAt[Int](__ \ "s" \ "a")) shouldBe None
    read(WireReads.lenientAt[String](__ \ "o" \ "a")) shouldBe None
  }

  "the array readers" should "take all elements or none, or drop the malformed ones, as each says" in {
    read(WireReads.allOrEmpty[Int]("ints")) shouldBe Seq(1, 2)
    read(WireReads.allOrEmpty[Int]("mixed")) shouldBe Nil
    read(WireReads.allOrEmpty[Int]("missing")) shouldBe Nil
    read(WireReads.seqAtOrEmpty[Int](__ \ "deep" \ "list")) shouldBe Seq(1, 2)
    read(WireReads.seqAtOrEmpty[Int](__ \ "mixed")) shouldBe Nil
    read(WireReads.seqAtOrEmpty[Int](__ \ "deep" \ "nope")) shouldBe Nil
    read(WireReads.lenientSeqOrEmpty[Int]("ints")) shouldBe Seq(1, 2)
    read(WireReads.lenientSeqOrEmpty[Int]("mixed")) shouldBe Nil
    read(WireReads.lenientSeqOrEmpty[Int]("s")) shouldBe Nil
    read(WireReads.lenientSeq[Int], (body \ "mixed").get) shouldBe Seq(1, 3)
    WireReads.lenientSeq[Int].reads(Json.obj()).isError shouldBe true
    read(WireReads.lenientSeqAt[Int](__ \ "mixed")) shouldBe Seq(1, 3)
    read(WireReads.lenientSeqAt[Int](__ \ "s")) shouldBe Nil
    read(WireReads.lenientSeqAt[Int](__ \ "zz" \ "y")) shouldBe Nil
    read(WireReads.lenientSeqField[Int]("mixed")) shouldBe Some(Seq(1, 3))
    read(WireReads.lenientSeqField[Int]("s")) shouldBe None
    read(WireReads.lenientSeqField[Int]("missing")) shouldBe None
  }

  "everywhere" should "find every value at a key, at any depth, in document order" in {
    read(WireReads.everywhere[Int]("id")) shouldBe Seq(1, 2, 3)
    read(WireReads.everywhere[Int]("a")) shouldBe Seq(1)
    read(WireReads.everywhere[String]("id")) shouldBe Nil
  }

  "the number readers" should "accept a number or numeric text, and report what they refuse" in {
    read(WireReads.intOrNumericString, JsString("2026")) shouldBe Some(2026)
    read(WireReads.intOrNumericString, JsNumber(7)) shouldBe Some(7)
    read(WireReads.intOrNumericString, JsString("abc")) shouldBe None
    read(WireReads.intOrNumericString, JsBoolean(true)) shouldBe None
    read(WireReads.lenientIntOrString("n")) shouldBe Some(4)
    read(WireReads.lenientIntOrString("s")) shouldBe None
    read(WireReads.lenientIntOrString("missing")) shouldBe None
    read(WireReads.lenientIntOrString("nul")) shouldBe None
    WireReads.numberOrText.reads(JsString("x")) shouldBe JsError("error.expected.numerictext")
    WireReads.numberOrText.reads(JsBoolean(true)) shouldBe JsError("error.expected.jsnumber")
  }

  "the text readers" should "trim, and drop blanks" in {
    read(WireReads.trimmedText("one")) shouldBe Some("solo")
    read(WireReads.trimmedText("blank")) shouldBe None
    read(WireReads.trimmedText("n")) shouldBe None
    read(WireReads.trimmedTextAt(__ \ "deep" \ "text")) shouldBe Some("t")
    read(WireReads.trimmedTextAt(__ \ "blank")) shouldBe None
    read(WireReads.trimmedStrings("tags")) shouldBe Seq("a", "b")
    read(WireReads.trimmedStrings("one")) shouldBe Seq("solo")
    read(WireReads.trimmedStrings("blank")) shouldBe Nil
    read(WireReads.trimmedStrings("n")) shouldBe Nil
    read(WireReads.trimmedStrings("missing")) shouldBe Nil
  }

  "the list readers" should "read elements as the element type, names, comma items, first and entries" in {
    read(WireReads.items[Int]("mixed")) shouldBe Seq(1, 3)
    read(WireReads.items[Int]("s")) shouldBe Nil
    read(WireReads.names("names")) shouldBe Seq("Dramat", "Comedy")
    read(WireReads.names("missing")) shouldBe Nil
    read(WireReads.objectNames("objs")) shouldBe Seq("A", " ")
    read(WireReads.objectNames("s")) shouldBe Nil
    read(WireReads.commaItems("csv")) shouldBe Seq("Joel Coen", "Ethan Coen")
    read(WireReads.commaItems("n")) shouldBe Nil
    read(WireReads.commaItems("missing")) shouldBe Nil
    read(WireReads.firstOf[Int]("ints")) shouldBe Some(1)
    read(WireReads.firstOf[Int]("names")) shouldBe None
    read(WireReads.firstOf[Int]("s")) shouldBe None
    read(WireReads.firstOf[Int]("missing")) shouldBe None
    read(WireReads.entries[Int], (body \ "pairs").get) shouldBe Seq("k" -> 1, "i" -> 2)
    WireReads.entries[Int].reads(JsString("x")).isError shouldBe true
    read(WireReads.entriesOrEmpty[Int]("pairs")) shouldBe Seq("k" -> 1, "i" -> 2)
    read(WireReads.entriesOrEmpty[Int]("s")) shouldBe Nil
    read(WireReads.entriesOrEmpty[Int]("missing")) shouldBe Nil
  }

  "the presence readers" should "tell a held null from an absent key, and a non-object body from both" in {
    read(WireReads.present("nul")) shouldBe Some(JsNull)
    read(WireReads.present("missing")) shouldBe None
    read(WireReads.present("s"), JsString("not an object")) shouldBe None
    read(WireReads.holds("nul")) shouldBe true
    read(WireReads.holds("missing")) shouldBe false
    read(WireReads.presentAs[Int]("n")) shouldBe Some(4)
    read(WireReads.presentAs[Int]("missing")) shouldBe None
    WireReads.presentAs[Int].apply("s").reads(body).isError shouldBe true
    read(WireReads.presentAll(Seq("s", "missing", "nul", "n"))) shouldBe Seq("s" -> JsString("x"), "nul" -> JsNull, "n" -> JsNumber(4))
  }
}
