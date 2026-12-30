package tools

import java.net.{ServerSocket, URI}
import java.net.http.{HttpRequest, HttpTimeoutException}
import java.time.Duration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.AddressFailoverCases.{both, policy, t0}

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

  "a refused connect to a host with another address" should "be asked again on the next one, saying so, and fail once none is left" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.Active)
    failover.lookup("localhost", policy, both)      // the host's two addresses are known, as the JDK resolver's lookup leaves them
    val closed = { val socket = new ServerSocket(0); try socket.getLocalPort finally socket.close() }
    val url    = s"http://localhost:$closed/failover-${java.util.UUID.randomUUID()}"
    val name   = s"HttpTransportSpec.${java.util.UUID.randomUUID()}"
    val log    = ClassLog.named(name)
    an[java.io.IOException] should be thrownBy
      new HttpTransport(None, javax.net.ssl.SSLContext.getDefault, _ => budget, _ => budget, failover, play.api.Logger(name)).send(get(url))
    val lines  = log.about(url)   // every thread: the retry is logged on the pool the failed connect ran on
    lines shouldBe List("info" -> s"$url: connect to one of its host's addresses failed (ConnectException), trying the next")
  }
}
