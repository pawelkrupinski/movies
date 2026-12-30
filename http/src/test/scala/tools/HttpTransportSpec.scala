package tools

import java.net.{ServerSocket, URI}
import java.net.http.{HttpRequest, HttpTimeoutException}
import java.time.Duration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.AddressFailoverCases.t0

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
}
