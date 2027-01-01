package tools

import java.net.{ServerSocket, URI}
import java.net.http.{HttpRequest, HttpTimeoutException}
import java.time.Duration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.AddressFailoverCases.{dead, live, policy, t0}

/** [[HttpTransport]] driven directly: the request carries no `timeout` of its own, so the JDK's header timer never
 *  runs and only the transport's own whole-exchange deadline can end a host that answers nothing. */
class HttpTransportSpec extends AnyFlatSpec with Matchers {
  private val budget = Duration.ofMillis(150)

  private def transport(addresses: AddressFailover) =
    new HttpTransport(None, javax.net.ssl.SSLContext.getDefault, _ => budget, _ => budget, addresses, play.api.Logger("HttpTransportSpec"))

  private def get(url: String) = HttpRequest.newBuilder(URI.create(url)).GET().build()

  "an exchange with a host that never answers" should "fail at the connect plus request budget, saying how long that was" in {
    val silent = new ServerSocket(0)
    try {
      val failure = the[HttpTimeoutException] thrownBy
        transport(new AddressFailover(new MutableClock(t0), FailoverMode.OrderOnly)).send(get(s"http://localhost:${silent.getLocalPort}/"))
      failure.getMessage shouldBe "no complete response within 300ms"
    } finally silent.close()
  }

  "an exchange past its deadline" should "be cancelled with its running work interrupted, and fail as a timeout" in {
    val interruptFlags = new java.util.concurrent.ConcurrentLinkedQueue[Boolean]()
    val stalled = new java.util.concurrent.CompletableFuture[String] {
      override def cancel(mayInterruptIfRunning: Boolean): Boolean = { interruptFlags.add(mayInterruptIfRunning); super.cancel(mayInterruptIfRunning) }
    }
    val failure = the[java.util.concurrent.ExecutionException] thrownBy HttpTransport.within(stalled, Duration.ofMillis(50)).get()
    failure.getCause shouldBe a[HttpTimeoutException]
    failure.getCause.getMessage shouldBe "no complete response within 50ms"
    scala.jdk.CollectionConverters.IterableHasAsScala(interruptFlags).asScala.toList shouldBe List(true)
  }

  /** A clock that moves a second on every reading, so each failure the failover records has a moment of its own. */
  private final class TickingClock extends java.time.Clock {
    private val seconds = new java.util.concurrent.atomic.AtomicLong(0)
    def instant(): java.time.Instant                 = t0.plusSeconds(seconds.incrementAndGet())
    def getZone: java.time.ZoneId                    = java.time.ZoneOffset.UTC
    override def withZone(zone: java.time.ZoneId): java.time.Clock = this
  }

  "a connect refused at the host's first address" should "be asked again on the next, each blamed, until the most addresses are tried" in {
    val closed   = { val s = new ServerSocket(0); val port = s.getLocalPort; s.close(); port }
    val failover = new AddressFailover(new TickingClock, FailoverMode.Active)
    val (a, b, c) = (dead, live, java.net.InetAddress.getByAddress(Array[Byte](10, 0, 0, 3)))
    val three     = (_: String) => Seq(a, b, c)
    failover.lookup("localhost", policy, three)
    an[java.net.ConnectException] should be thrownBy transport(failover).send(get(s"http://localhost:$closed/refused"))
    // the first two tries each blamed the address they went to; the third was the last (AddressFailover.MostAddressesTried)
    failover.lookup("localhost", policy, three) shouldBe Seq(c, a, b)
  }
}
