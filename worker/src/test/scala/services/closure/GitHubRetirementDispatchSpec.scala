package services.closure

import clients.tools.{FailingHttpFetch, PostedWithHeadersHttpFetch}
import org.scalatest.LoneElement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import tools.HttpStatusException

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

/** The retirement dispatch goes out through the injected fetch chain, as every external call does: one authenticated POST
 *  to the workflow's endpoint, and a refusal is the chain's own failure, so the sweep tries again next time. */
class GitHubRetirementDispatchSpec extends AnyFlatSpec with Matchers with LoneElement {

  private val token   = settings.GitHubDispatchToken("dispatch-token")
  private val request = RetirementRequest(RosterEntry(RosterDirectory("germany"), "A0609"), "Kino Hochland", "evidence line",
    Seq(LiveCheck("website", "https://kino-hochland.example/")))

  private final case class Sent(url: String, body: String, headers: Map[String, String])

  "a dispatch" should "POST the workflow's inputs to its endpoint, with the token as a bearer" in {
    val sent = new ConcurrentLinkedQueue[Sent]
    val http = new PostedWithHeadersHttpFetch((url, body, headers) => { sent.add(Sent(url, body, headers)); "" })
    new GitHubRetirementDispatch(token, http).request(RosterDirectory("germany"), Seq(request))

    val post = sent.asScala.toList.loneElement
    post.url shouldBe GitHubRetirementDispatch.Endpoint
    post.headers shouldBe Map("Authorization" -> "Bearer dispatch-token", "Accept" -> "application/vnd.github+json")
    val inputs = Json.parse(post.body)
    (inputs \ "ref").as[String] shouldBe "main"
    (inputs \ "inputs" \ "roster").as[String] shouldBe "germany"
    Json.parse((inputs \ "inputs" \ "venues").as[String]) shouldBe Json.toJson(Seq(GitHubRetirementDispatch.venueJson(request)))
  }

  it should "fail when the answer is a refusal, so the sweep asks again" in {
    val refused = new FailingHttpFetch(422)
    an[HttpStatusException] should be thrownBy new GitHubRetirementDispatch(token, refused).request(RosterDirectory("germany"), Seq(request))
  }

  // Which roster directory's retired.json takes a venue's id: each data-driven country has its own, Poland's and the UK's none.
  "a venue's roster entry" should "name the directory of the roster that lists it, with the id that roster knows it by" in {
    val (german, germanId) = models.GermanRoster.theaterIdByCinema.iterator.next()
    val (spanish, spanishId) = models.SpanishRoster.theaterIdByCinema.iterator.next()
    val (us, usSlug) = models.UsRoster.flicksSlugByCinema.iterator.next()
    RosterEntry.of(german) shouldBe Some(RosterEntry(RosterDirectory("germany"), germanId.value))
    RosterEntry.of(spanish) shouldBe Some(RosterEntry(RosterDirectory("spain"), spanishId.value))
    RosterEntry.of(us) shouldBe Some(RosterEntry(RosterDirectory("us"), usSlug.value))
    RosterEntry.of(models.Multikino) shouldBe None
  }
}
