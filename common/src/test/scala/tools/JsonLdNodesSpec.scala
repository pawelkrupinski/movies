package tools

import org.jsoup.Jsoup
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The schema.org nodes of a page's JSON-LD blocks, however each block packs them. */
class JsonLdNodesSpec extends AnyFlatSpec with Matchers {

  private def page(blocks: String*): String =
    blocks.map(b => s"""<script type="application/ld+json">$b</script>""").mkString("<html><head>", "", "</head></html>")

  "JsonLdNodes" should "flatten a top-level array and a @graph, recursively, in page order" in {
    // kinomalta.pl's shape: a top-level array holding a @graph wrapper; pionier1907.pl's: a bare @graph wrapper.
    val html = page(
      """{"@type":"ScreeningEvent","name":"a"}""",
      """[{"@context":"https://schema.org","@graph":[{"@type":"WebPage","name":"b"},[{"@type":"Movie","name":"c"}]]}]""",
      """{"@graph":[{"@type":"Movie","name":"d","@graph":[{"@type":"Person","name":"e"}]}]}"""
    )
    val names = JsonLdNodes.of(html).all.flatMap(n => (n \ "name").asOpt[String])
    names shouldBe Seq("a", "b", "c", "d", "e")
    JsonLdNodes.of(Jsoup.parse(html)) shouldBe JsonLdNodes.of(html)
  }

  it should "leave out a block that is not JSON, and a block that holds no object" in {
    val html = page("""{"@type":"Movie",""", "null", "42", """{"@type":"Movie","name":"kept"}""")
    JsonLdNodes.of(html).all.map(n => (n \ "name").as[String]) shouldBe Seq("kept")
  }

  "hasType and ofType" should "accept @type as a string or an array" in {
    val nodes = JsonLdNodes.from(Seq(Json.parse(
      """[{"@type":"Movie","name":"one"},{"@type":["CreativeWork","Movie"],"name":"two"},
        |{"@type":"VideoObject","name":"trailer"},{"name":"untyped"}]""".stripMargin)))
    nodes.ofType("Movie").map(n => (n \ "name").as[String]) shouldBe Seq("one", "two")
    JsonLdNodes.types(nodes.all(1)) shouldBe Seq("CreativeWork", "Movie")
    JsonLdNodes.types(nodes.all(3)) shouldBe Nil
    JsonLdNodes.hasType(nodes.all(2), "Movie") shouldBe false
  }

  "aggregateRating" should "read ratingValue as a number or a string, and nothing else" in {
    def rating(value: String) = JsonLdNodes.aggregateRating(Json.parse(s"""{"aggregateRating":{"ratingValue":$value}}"""))
    rating("85") shouldBe Some(85)
    rating("\"94\"") shouldBe Some(94)
    rating("\"n/a\"") shouldBe None
    JsonLdNodes.aggregateRating(Json.obj("@type" -> "Movie")) shouldBe None
  }
}
