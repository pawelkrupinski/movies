package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.http.HttpConnectTimeoutException
import java.net.ConnectException
import java.time.{Duration, Instant}
import java.util.concurrent.CompletableFuture

/** The pure decisions the http tools' effectful methods dispatch on. */
class MixedSplitsSpec extends AnyFlatSpec with Matchers {

  "HttpTransport.curableByNextAddress" should "say yes for a connect failure the next address may cure" in {
    val refused = new ConnectException("refused")
    HttpTransport.curableByNextAddress(refused, viaProxy = false, tried = 1) shouldBe true
    val slow = new HttpConnectTimeoutException("slow")
    HttpTransport.curableByNextAddress(slow, viaProxy = false, tried = 2) shouldBe true
  }

  it should "say no through a proxy, past the most addresses, or for another failure" in {
    val refused = new ConnectException("refused")
    HttpTransport.curableByNextAddress(refused, viaProxy = true, tried = 1) shouldBe false
    HttpTransport.curableByNextAddress(refused, viaProxy = false, tried = AddressFailover.MostAddressesTried) shouldBe false
    HttpTransport.curableByNextAddress(new java.io.IOException("x"), viaProxy = false, tried = 1) shouldBe false
  }

  "FutureAwait.join" should "return the result, and rethrow a failure as its cause" in {
    FutureAwait.join(CompletableFuture.completedFuture(7)) shouldBe 7
    val boom = new IllegalStateException("boom")
    the[IllegalStateException] thrownBy FutureAwait.join(CompletableFuture.failedFuture[Int](boom)) shouldBe theSameInstanceAs(boom)
  }

  "AddressOrder.ordered" should "put reachable addresses first and the longest-failed of the others next" in {
    val (a, b, c, d) = ("a", "b", "c", "d")
    val at       = Instant.parse("2026-12-03T10:00:00Z")
    val remember = Duration.ofMinutes(30)
    val failures = Map(a -> at.minusSeconds(60), b -> at.minusSeconds(600), d -> at.minusSeconds(3600))
    // d failed longer ago than `remember`: reachable again, and keeps its place among the reachable.
    AddressOrder.ordered(Seq(a, b, c, d), failures.get, at, remember) shouldBe Seq(c, d, b, a)
    AddressOrder.anyUntried(Seq(a, b), failures.get, at, remember) shouldBe false
    AddressOrder.anyUntried(Seq(a, c), failures.get, at, remember) shouldBe true
  }

  "RememberingDetailFetch.toRemember" should "keep a body and a permanent failure, and nothing else" in {
    RememberingDetailFetch.toRemember(Right(HttpReply("body"))) shouldBe Some(Right(HttpReply("body")))
    RememberingDetailFetch.toRemember(Left(new HttpStatusException(404, "GET", "u", None))) shouldBe Some(Left(404))
    RememberingDetailFetch.toRemember(Left(new HttpStatusException(503, "GET", "u", None))) shouldBe None
  }

  "RememberingDetailFetch.replay" should "give a body back, or throw the remembered status" in {
    RememberingDetailFetch.replay("u", Right(HttpReply("body"))) shouldBe HttpReply("body")
    (the[HttpStatusException] thrownBy RememberingDetailFetch.replay("u", Left(410))).code shouldBe 410
  }

  "BestEffort" should "swallow an exception and let an error through" in {
    noException should be thrownBy BestEffort(throw new IllegalStateException("late"))
    an[AssertionError] should be thrownBy BestEffort(throw new AssertionError("bug"))
  }
}
