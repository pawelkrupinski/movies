package clients.tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import settings.FixtureRoot
import tools.{ForwardingHttpFetch, HttpFetch, HttpReply, ScratchDirectories}

import java.nio.file.Files
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

/** The fixture decorators -- the replay with some requests patched, the recorder -- pass every member to the fetch they
 *  wrap as it was asked: a POST's headers (an API naming its tenant in one), a reply's content type (what a JSON read
 *  tells a page by), a note about an unexpected reply. Each used to extend the bare trait and inherit its defaults,
 *  which refuse a header POST, forget the content type and drop the note. */
class FixtureDecoratorsForwardSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  /** The wire: answers JSON, and writes down what reached it. */
  private final class Wire extends ForwardingHttpFetch {
    private val answering = new ConstantHttpFetch("""{"ok":true}""")
    override protected def around[T](url: String)(call: HttpFetch => T): T = call(answering)
    override protected def next(url: String): HttpFetch = answering
    private val log = new ConcurrentLinkedQueue[String]()
    def reached: List[String] = log.asScala.toList
    override def get(url: String): String = { log.add(s"GET $url"); """{"ok":true}""" }
    override def getReply(url: String, headers: Map[String, String]): HttpReply =
      HttpReply(get(url), contentType = Some("application/json"))
    override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String = {
      log.add(s"POST $url $body ${headers.toSeq.sorted.mkString(",")}"); """{"posted":true}"""
    }
    override def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit = { log.add(s"NOTE $url"); () }
  }

  private val Url    = "https://api.example.test/graphql"
  private val Tenant = Map("X-Tenant" -> "kinowo")

  private val decorators: Seq[(String, HttpFetch => HttpFetch)] = Seq(
    "PatchedHttpFetch"   -> (wire => new PatchedHttpFetch(wire)({ case url if url.contains("never") => "patched" })),
    "RecordingHttpFetch" -> (wire => new RecordingHttpFetch("forwarding", wire, root = FixtureRoot(tempDirectory("fixture-forward")))))

  decorators.foreach { case (name, decorate) =>
    name should "send a POST's headers on to the fetch it wraps" in {
      val wire = new Wire
      decorate(wire).post(Url, "{q}", "application/json", Tenant) shouldBe """{"posted":true}"""
      wire.reached shouldBe List(s"POST $Url {q} (X-Tenant,kinowo)")
    }

    it should "keep the content type of the reply it was given" in {
      decorate(new Wire).getReply(Url, Tenant).contentType shouldBe Some("application/json")
    }

    it should "pass a note about an unexpected reply down to the fetch that answered" in {
      val wire = new Wire
      decorate(wire).noteUnexpectedContent(Url, Nil)
      wire.reached shouldBe List(s"NOTE $Url")
    }
  }

  "PatchedHttpFetch" should "answer a patched POST itself, and leave the rest to the fetch it wraps" in {
    val wire  = new Wire
    val fetch = new PatchedHttpFetch(wire)(PartialFunction.empty, { case (_, body) if body == "{down}" => "patched" })
    fetch.post(Url, "{down}", "application/json", Map.empty) shouldBe "patched"
    fetch.post(Url, "{up}", "application/json", Map.empty) shouldBe """{"posted":true}"""
    wire.reached shouldBe List(s"POST $Url {up} ")
  }

  "RecordingHttpFetch" should "record what a header POST and a reply were answered" in {
    val root      = tempDirectory("fixture-forward")
    val recording = new RecordingHttpFetch("forwarding", new Wire, root = FixtureRoot(root))
    recording.post(Url, "{q}", "application/json", Tenant)
    recording.getReply(s"$Url?page=1", Tenant)
    // A POST sent with headers is a request apart from the header-less one: its file name carries the header names.
    Files.readString(root.resolve("forwarding").resolve(RecordingHttpFetch.fixtureKey(Url, Some("{q}"), headerNames = RecordingHttpFetch.headerNames(Tenant)))) shouldBe """{"posted":true}"""
    Files.readString(root.resolve("forwarding").resolve(RecordingHttpFetch.fixtureKey(s"$Url?page=1"))) shouldBe """{"ok":true}"""
  }
}
