package tools

import com.sun.net.httpserver.HttpExchange
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.Results

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import scala.concurrent.Future
import scala.jdk.OptionConverters.*

/** How a served route answers: [[TestHttpServer.respond]] and [[TestHttpServer.respondWith]] are the one writer of a status, headers
 *  and body, so a controller's answer reaches the browser as the app would send it. Plain HTTP, no Chrome. */
class TestHttpServerSpec extends AnyFlatSpec with Matchers with SuiteConfiguration {

  private def get(route: HttpExchange => Boolean): HttpResponse[String] = {
    val server = new TestHttpServer(PartialFunction.empty, dynamicRoute = route)
    try HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NEVER).build()
      .send(HttpRequest.newBuilder(URI.create(server.baseUrl + "/x")).build(), HttpResponse.BodyHandlers.ofString())
    finally server.close()
  }

  private def contentType(response: HttpResponse[String]): Option[String] = response.headers().firstValue("Content-Type").toScala

  "a controller's JSON answer" should "arrive with its status, body and own content type" in {
    val response = get(TestHttpServer.respondWith(_, Future.successful(Results.Created("""{"a":1}""").as("application/json"))))
    response.statusCode() shouldBe 201
    response.body() shouldBe """{"a":1}"""
    contentType(response) shouldBe Some("application/json; charset=UTF-8")
  }

  "a controller's redirect" should "keep its Location and carry no body or content type" in {
    val response = get(TestHttpServer.respondWith(_, Future.successful(Results.Redirect("/elsewhere"))))
    response.statusCode() shouldBe 303
    response.headers().firstValue("Location").toScala shouldBe Some("/elsewhere")
    response.body() shouldBe ""
    contentType(response) shouldBe None
  }

  "a 304 or an empty body" should "send no body, whatever the content type asked for" in {
    val notModified = get(TestHttpServer.respond(_, 304, "ignored".getBytes, Some("application/json"), Seq("ETag" -> "\"v\"")))
    notModified.statusCode() shouldBe 304
    notModified.body() shouldBe ""
    notModified.headers().firstValue("ETag").toScala shouldBe Some("\"v\"")
    val empty = get(TestHttpServer.respond(_, 204, Array.emptyByteArray, Some("text/plain"), Nil))
    empty.statusCode() shouldBe 204
    contentType(empty) shouldBe None
  }
}
