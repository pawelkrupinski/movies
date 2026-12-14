package tools

import java.util.concurrent.{CompletableFuture, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{Json, Reads}

/** The normalizing fetch reads a TMDB body to file it and the client then reads the very same
 *  `String`: shared, the second read of the same wire class is the first one's value. */
class JsonBodiesSpec extends AnyFlatSpec with Matchers {
  import JsonBodiesSpec.*

  "JsonBodies" should "hand a body's decode back to the next read of that same body as that class, once" in {
    val bodies = new JsonBodies
    val body   = """{"id": 1018, "credits": {"crew": [{"job": "Director", "name": "Wojciech Has"}]}}"""
    val first  = bodies.decoded[Film](body)
    bodies.decoded[Film](body) should be theSameInstanceAs first
    val third = bodies.decoded[Film](body)
    third should not be theSameInstanceAs(first)
    third shouldBe first
    first shouldBe Film(1018)
  }

  it should "leave the classes decoded alongside for the next reader, and clear the body's entry when one is taken" in {
    val bodies = new JsonBodies
    val body   = """{"id": 7, "title": "Obcy"}"""
    bodies.decodedAlongside[Film](body, Seq(JsonBodies.View.of[Title])) shouldBe Film(7)
    bodies.retained shouldBe true
    bodies.decoded[Title](body) shouldBe Title(Some("Obcy"))
    bodies.retained shouldBe false
  }

  it should "leave a class that fails to decode out, its reader failing for itself" in {
    val bodies = new JsonBodies
    val body   = """{"id": 7}"""
    bodies.decodedAlongside[Film](body, Seq(JsonBodies.View.of[Strict])) shouldBe Film(7)
    a[play.api.libs.json.JsResultException] should be thrownBy bodies.decoded[Strict](body)
  }

  it should "decode an equal body that is not the same string anew" in {
    val bodies = new JsonBodies
    val body   = """{"id": 1}"""
    val first  = bodies.decoded[Film](body)
    bodies.decoded[Film](new String(body.toCharArray)) should not be theSameInstanceAs(first)
    bodies.decoded[Film](body) should be theSameInstanceAs first
  }

  it should "hand the decode to the reader of the same body on another thread, once, with no thread holding it" in {
    val bodies = new JsonBodies
    val body   = """{"id": 1}"""
    val first  = bodies.decoded[Film](body)
    bodies.retained shouldBe true
    val other = CompletableFuture.supplyAsync(() => bodies.decoded[Film](body)).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    other should be theSameInstanceAs first
    bodies.retained shouldBe false
  }
}

object JsonBodiesSpec {
  final case class Film(id: Int)
  final case class Title(title: Option[String])
  given Reads[Film]  = Json.reads[Film]
  given Reads[Title] = Json.reads[Title]
  final case class Strict(required: String)
  given Reads[Strict] = Json.reads[Strict]
}
