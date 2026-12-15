package tools

import clients.tools.{ConstantHttpFetch, FailingHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.util.zip.GZIPInputStream

/** The answers file a small replay reads: what a recording keeps (a body, bytes, a status, another failure) is written in
 *  the file's one shape and replayed as what was recorded, and what a replay does not hold is a counted 404. */
class RecordedResponsesSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private val Page = "https://example.com/page"
  private val Raw  = "https://example.com/raw"

  private def recorded(source: HttpFetch): RecordedResponses = {
    val responses = RecordedResponses.recording(source)
    // A recorded failure is thrown as it will replay, the first time too.
    scala.util.Try(responses.get(Page)); scala.util.Try(responses.getBytes(Raw))
    responses
  }

  private def textOf(path: java.nio.file.Path): String = {
    val in = new GZIPInputStream(java.nio.file.Files.newInputStream(path))
    try new String(in.readAllBytes(), StandardCharsets.UTF_8) finally in.close()
  }

  "a recorded body and recorded bytes" should "be written as text and b64 and replayed as they were" in {
    val path = tempDirectory("recorded-responses").resolve("answers.json.gz")
    recorded(new ConstantHttpFetch("héllo")).write(path)

    textOf(path) shouldBe s"""{"BYTES $Raw":{"b64":"aMOpbGxv"},"GET $Page":{"text":"héllo"}}"""
    val replay = RecordedResponses.replaying(path)
    replay.get(Page) shouldBe "héllo"
    replay.getBytes(Raw) shouldBe "héllo".getBytes(StandardCharsets.UTF_8)
    replay.misses shouldBe 0
  }

  "a recorded failure" should "replay as the status it carried, or as the kind of failure it was" in {
    val path = tempDirectory("recorded-responses").resolve("answers.json.gz")
    val status = recorded(new FailingHttpFetch(503))
    status.write(path)
    textOf(path) shouldBe s"""{"BYTES $Raw":{"status":503},"GET $Page":{"status":503}}"""
    val code = the[HttpStatusException] thrownBy RecordedResponses.replaying(path).get(Page)
    (code.code, code.method, code.url) shouldBe ((503, "GET", Page))

    val other = tempDirectory("recorded-responses").resolve("other.json.gz")
    recorded(new FailingHttpFetch((_, _) => new java.io.IOException("reset"))).write(other)
    textOf(other) shouldBe s"""{"BYTES $Raw":{"failure":"IOException"},"GET $Page":{"failure":"IOException"}}"""
    (the[CachedEnrichmentFailure] thrownBy RecordedResponses.replaying(other).get(Page)).getMessage shouldBe s"IOException (recorded) for $Page"
  }

  "a replay" should "answer a request the file lacks with a counted 404, and never ask a rating host" in {
    val path = tempDirectory("recorded-responses").resolve("answers.json.gz")
    recorded(new ConstantHttpFetch("x")).write(path)
    val replay = RecordedResponses.replaying(path)
    (the[HttpStatusException] thrownBy replay.get("https://example.com/unknown")).code shouldBe 404
    replay.misses shouldBe 1
    (the[HttpStatusException] thrownBy recordedAnswering("https://www.metacritic.com/movie/x").get("https://www.metacritic.com/movie/x")).code shouldBe 404
  }

  private def recordedAnswering(url: String): RecordedResponses = RecordedResponses.recording(new ConstantHttpFetch(s"asked $url"))
}
