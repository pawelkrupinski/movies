package tools

import clients.tools.AnyMethodByUrlHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import scala.collection.mutable
import scala.util.{Failure, Success, Try}

/** The decorators that watch what passes and change none of it: a [[RequestJournal]] writes down every request,
 *  answered or failed; a [[ReplyTap]] tells its listener every text reply, or the failure in its place. */
class ObservingDecoratorsSpec extends AnyFlatSpec with Matchers {

  private val Wire = new AnyMethodByUrlHttpFetch(url => if url.contains("down") then throw new IOException(s"$url refused") else s"page $url")

  "a request journal" should "write down each request's method, URL, body and failure, in order, and answer as the wire did" in {
    val journal = new RequestJournal(Wire)
    journal.get("https://a.test/1") shouldBe "page https://a.test/1"
    new String(journal.getBytes("https://a.test/2"), "UTF-8") shouldBe "page https://a.test/2"
    journal.post("https://a.test/q", "{p:1}", "application/json") shouldBe "page https://a.test/q"
    val refused = intercept[IOException](journal.get("https://a.test/down"))
    journal.entries shouldBe Seq(
      RequestJournal.Entry("GET", "https://a.test/1", None, None),
      RequestJournal.Entry("BYTES", "https://a.test/2", None, None),
      RequestJournal.Entry("POST", "https://a.test/q", Some("{p:1}"), None),
      RequestJournal.Entry("GET", "https://a.test/down", None, Some(refused)))
    journal.gets shouldBe Seq("https://a.test/1", "https://a.test/2", "https://a.test/down")
    journal.posts shouldBe Seq("https://a.test/q")
    journal.postBodies shouldBe Seq("{p:1}")
    journal.size shouldBe 4
  }

  it should "hand over the entries written so far, and start again empty" in {
    val journal = new RequestJournal(Wire)
    journal.get("https://a.test/1")
    journal.drain().map(_.url) shouldBe Seq("https://a.test/1")
    journal.get("https://a.test/2")
    journal.drain().map(_.url) shouldBe Seq("https://a.test/2")
    journal.size shouldBe 0
  }

  private final class Heard extends ReplyTap.Listener {
    val replies = mutable.ListBuffer.empty[String]
    def replied(method: String, url: String, reply: Try[String]): Unit = { replies += s"$method $url $reply"; () }
    def repliedToPost(url: String, body: String, reply: Try[String]): Unit = { replies += s"POST $url $body $reply"; () }
  }

  "a reply tap" should "tell its listener each reply and each failure, and answer as the wire did" in {
    val heard = new Heard
    val tap   = new ReplyTap(Wire, heard)
    tap.get("https://a.test/1") shouldBe "page https://a.test/1"
    tap.getReply("https://a.test/2", Map("h" -> "v")).body shouldBe "page https://a.test/2"
    tap.post("https://a.test/q", "{p}", "application/json") shouldBe "page https://a.test/q"
    val refused = intercept[IOException](tap.get("https://a.test/down"))
    heard.replies.toList shouldBe List(
      s"GET https://a.test/1 ${Success("page https://a.test/1")}",
      s"GET https://a.test/2 ${Success("page https://a.test/2")}",
      s"POST https://a.test/q {p} ${Success("page https://a.test/q")}",
      s"GET https://a.test/down ${Failure(refused)}")
  }

  it should "tell its listener a GET with headers as a GET" in {
    val heard = new Heard
    new ReplyTap(Wire, heard).get("https://a.test/h", Map("h" -> "v")) shouldBe "page https://a.test/h"
    heard.replies.toList shouldBe List(s"GET https://a.test/h ${Success("page https://a.test/h")}")
  }

  it should "pass a byte read untapped" in {
    val heard = new Heard
    new String(new ReplyTap(Wire, heard).getBytes("https://a.test/b"), "UTF-8") shouldBe "page https://a.test/b"
    heard.replies shouldBe empty
  }
}
