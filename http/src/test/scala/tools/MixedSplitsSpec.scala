package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.http.HttpConnectTimeoutException
import java.net.ConnectException
import java.time.{Duration, Instant}
import java.util.concurrent.CompletableFuture

/** The pure decisions the http tools' effectful methods dispatch on. */
class MixedSplitsSpec extends AnyFlatSpec with Matchers {

  private val proxyConfig = ProxyConfig("proxy.test", Seq(10001), tools.ProxyUser("u"), tools.ProxyPassword("p"))

  "HttpTransport.cureOf" should "say yes for a connect failure the next address may cure" in {
    val refused = new ConnectException("refused")
    HttpTransport.cureOf(refused, proxy = None, tried = 1) shouldBe ConnectCure.Curable
    val slow = new HttpConnectTimeoutException("slow")
    HttpTransport.cureOf(slow, proxy = None, tried = 2) shouldBe ConnectCure.Curable
  }

  it should "say no through a proxy, past the most addresses, or for another failure" in {
    val refused = new ConnectException("refused")
    HttpTransport.cureOf(refused, proxy = Some(proxyConfig), tried = 1) shouldBe ConnectCure.Incurable
    HttpTransport.cureOf(refused, proxy = None, tried = AddressFailover.MostAddressesTried) shouldBe ConnectCure.Incurable
    HttpTransport.cureOf(new java.io.IOException("x"), proxy = None, tried = 1) shouldBe ConnectCure.Incurable
  }

  it should "say no when the host's name did not resolve: no address was contacted, so none is to blame" in {
    val unresolved = new ConnectException()
    unresolved.initCause(new java.nio.channels.UnresolvedAddressException()) // the shape the JDK's HttpClient fails with
    HttpTransport.cureOf(unresolved, proxy = None, tried = 1) shouldBe ConnectCure.Incurable
  }

  "FutureAwait.join" should "return the result, and rethrow a failure as its cause" in {
    FutureAwait.join(CompletableFuture.completedFuture(7)) shouldBe 7
    val boom = new IllegalStateException("boom")
    the[IllegalStateException] thrownBy FutureAwait.join(CompletableFuture.failedFuture[Int](boom)) shouldBe theSameInstanceAs(boom)
  }

  it should "cancel the future it was waiting on when its thread is interrupted, then rethrow the interrupt" in {
    val pending = new CompletableFuture[Int]
    Thread.currentThread().interrupt()
    an[InterruptedException] should be thrownBy FutureAwait.join(pending)
    pending.isCancelled shouldBe true
  }

  it should "cancel it asking for its running work to be interrupted" in {
    val flags   = new java.util.concurrent.ConcurrentLinkedQueue[Boolean]()
    val pending = new CompletableFuture[Int] {
      override def cancel(mayInterruptIfRunning: Boolean): Boolean = { flags.add(mayInterruptIfRunning); super.cancel(mayInterruptIfRunning) }
    }
    Thread.currentThread().interrupt()
    an[InterruptedException] should be thrownBy FutureAwait.join(pending)
    scala.jdk.CollectionConverters.IterableHasAsScala(flags).asScala.toList shouldBe List(true)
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

  "RememberingDetailFetch.replay" should "answer with the remembered reply, or throw the permanent status as a GET's" in {
    RememberingDetailFetch.replay("https://a.test/x", Right(HttpReply("body"))) shouldBe HttpReply("body")
    val gone = the[HttpStatusException] thrownBy RememberingDetailFetch.replay("https://a.test/x", Left(404))
    (gone.code, gone.method, gone.url) shouldBe ((404, "GET", "https://a.test/x"))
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

  "WarmedRetry" should "answer the retry after a warm-up, the warm-up's own refusal no error" in {
    var calls = 0
    WarmedRetry { calls += 1; if calls == 1 then throw new IllegalStateException("cold") else "ok" }(_ =>
      throw new IllegalStateException("refused")) shouldBe "ok"
  }

  it should "throw the retry's failure carrying the cold read's and the warm-up's" in {
    var calls = 0
    val thrown = the[IllegalStateException] thrownBy WarmedRetry[String, Nothing] {
      calls += 1; throw new IllegalStateException(s"read $calls")
    }(_ => throw new IllegalArgumentException("refused"))
    thrown.getMessage shouldBe "read 2"
    thrown.getSuppressed.map(_.getMessage).toList shouldBe List("read 1", "refused")
  }

  it should "let an error through without a retry" in {
    var calls = 0
    an[AssertionError] should be thrownBy WarmedRetry[String, Unit] { calls += 1; throw new AssertionError("bug") }(_ => ())
    calls shouldBe 1
  }
}
