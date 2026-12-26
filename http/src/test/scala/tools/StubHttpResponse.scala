package tools

import java.net.URI
import java.net.http.{HttpClient, HttpHeaders, HttpRequest, HttpResponse}
import java.util.Optional
import javax.net.ssl.SSLSession

import scala.jdk.CollectionConverters.*

/** A fixed [[HttpResponse]] for a spec of what a reply becomes: status, body bytes, headers and the URI it was served from. */
final case class StubHttpResponse(code: Int, content: Array[Byte], responseHeaders: Map[String, List[String]] = Map.empty,
                                  served: String = "https://example.test/served") extends HttpResponse[Array[Byte]] {
  def statusCode(): Int                                = code
  def body(): Array[Byte]                              = content
  def headers(): HttpHeaders                           = HttpHeaders.of(responseHeaders.map((name, values) => name -> values.asJava).asJava, (_, _) => true)
  def uri(): URI                                       = URI.create(served)
  def request(): HttpRequest                           = HttpRequest.newBuilder(uri()).build()
  def previousResponse(): Optional[HttpResponse[Array[Byte]]] = Optional.empty()
  def sslSession(): Optional[SSLSession]               = Optional.empty()
  def version(): HttpClient.Version                    = HttpClient.Version.HTTP_1_1
}
