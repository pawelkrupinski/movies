package tools

import java.util.concurrent.{CompletableFuture, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The normalizing fetch parses a TMDB body to file it and the client then parses the very same
 *  `String`: shared, the second parse is the first one's tree. */
class JsonBodiesSpec extends AnyFlatSpec with Matchers {

  "JsonBodies" should "hand a body's parse back to the next parse of that same body, once" in {
    val bodies = new JsonBodies
    val body   = """{"id": 1018, "credits": {"crew": [{"job": "Director", "name": "Wojciech Has"}]}}"""
    val first  = bodies.parse(body)
    bodies.parse(body) should be theSameInstanceAs first
    val third = bodies.parse(body)
    third should not be theSameInstanceAs(first)
    third shouldBe first
  }

  it should "parse an equal body that is not the same string anew" in {
    val bodies = new JsonBodies
    val body   = """{"id": 1}"""
    val first  = bodies.parse(body)
    bodies.parse(new String(body.toCharArray)) should not be theSameInstanceAs(first)
    bodies.parse(body) should be theSameInstanceAs first
  }

  it should "hand the parse to the reader of the same body on another thread, once, with no thread holding it" in {
    val bodies = new JsonBodies
    val body   = """{"id": 1}"""
    val first  = bodies.parse(body)
    bodies.retained shouldBe true
    val other = CompletableFuture.supplyAsync(() => bodies.parse(body)).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    other should be theSameInstanceAs first
    bodies.retained shouldBe false
  }
}
