package services.enrichment.scraping

import _root_.tools.{Equivalence, JsonLdBlocks}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}
import services.WireMutations.{mutations, reading}

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters.*
import scala.reflect.Selectable.reflectiveSelectable
import scala.util.Using

/** The DTO rewrite of the `Movie` node's readers reads every recorded page with JSON-LD, and every one-value mutation of its blocks
 *  (evenly sampled), as the hand lookups did ([[JsonLdAggregateRatingFrozen]]). Delete this and the frozen copy once landed. */
class JsonLdMovieWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Sampled = 150

  private def page(blocks: Seq[JsValue]): String =
    blocks.map(block => s"""<script type="application/ld+json">${Json.stringify(block)}</script>""").mkString("<html><body>", "", "</body></html>")

  private def htmlPages: Seq[String] =
    Using.resource(Files.walk(Paths.get("test", "resources", "fixtures"))) { stream =>
      stream.iterator().asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(".html")).toVector.sorted
        .map(p => new String(Files.readAllBytes(p), java.nio.charset.StandardCharsets.UTF_8)).filter(_.contains("ld+json"))
    }

  private def corpus: Seq[String] = htmlPages.flatMap { html =>
    val blocks = JsonLdBlocks.parsed(html)
    val mutated = blocks.zipWithIndex.flatMap { case (block, at) =>
      val all    = mutations(block).toSeq
      val stride = math.max(1, all.size / Sampled)
      all.zipWithIndex.collect { case (m, i) if i % stride == 0 => page(blocks.updated(at, m)) }
    }
    html +: mutated
  } ++ Seq("", "<html></html>", page(Seq(Json.obj("@type" -> "Movie", "director" -> "A", "actor" -> Json.arr("B", Json.obj("name" -> " C "), 5)))))

  /** What both the frozen reader and the rewrite offer, read by name. */
  private type Reader = {
    def rating: Option[Int]; def directorNames: Set[String]; def actorNames: Seq[String]; def name: Option[String]
    def duration: Option[String]; def describesFilm: Boolean; def datePublishedYear: Option[Int]
  }

  private def readings(j: Reader): Seq[String] =
    Seq(reading("rating")(j.rating), reading("directors")(j.directorNames), reading("actors")(j.actorNames), reading("name")(j.name),
      reading("duration")(j.duration), reading("describes")(j.describesFilm), reading("year")(j.datePublishedYear))

  private def frozen(html: String): Seq[String] = readings(JsonLdAggregateRatingFrozen.JsonLdFrozen(_root_.tools.JsonLdNodes.of(html)))
  private def current(html: String): Seq[String] = readings(JsonLdAggregateRating.JsonLd(_root_.tools.JsonLdNodes.of(html)))

  "JsonLdMovieWire" should "read every recorded page's Movie node, and every one-value mutation of it, as the hand lookups did" in {
    val verdict = Equivalence.assertEquivalent(corpus, frozen, current, minimum = 1000, show = _.take(160))
    info(s"movie node: ${verdict.compared} pages compared, ${verdict.distinct} distinct readings")
  }
}
