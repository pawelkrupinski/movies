package quality

import scala.meta.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The ports' decorators, one shape each that counts and its twin that does not (CLAUDE.md, "A port's cross-cutting concerns
 *  are decorators", the owner, 2026-12-14). */
class PortDecoratorsSpec extends AnyFlatSpec with Matchers {

  private val row = Seq("port", "HttpFetch GetOnlyHttpFetch", "ForwardingHttpFetch", "RealHttpFetch HttpTransport",
    "ConstantHttpFetch", "HttpClient.newBuilder HttpClient.newHttpClient", "why").mkString("\t")
  private val ports = PortDecorators.registry(Seq("# a comment", "limit\tcognitive\t10\tscala", row))

  private def tree(source: String): Source = MethodMeasures.parse("Example.scala", source).fold(fail(_), identity)
  private def found(source: String): Map[String, Seq[String]] =
    PortDecorators.of(tree(source), ports).map { case (kind, fs) => kind -> fs.map(_.what) }

  "the registry" should "read each port row: its traits, base, transports, fakes and transport constructors" in {
    ports shouldBe Seq(PortDecorators.Port(Seq("HttpFetch", "GetOnlyHttpFetch"), "ForwardingHttpFetch",
      Set("RealHttpFetch", "HttpTransport"), Set("ConstantHttpFetch"), Seq("HttpClient" -> "newBuilder", "HttpClient" -> "newHttpClient")))
  }

  "a bare implementation" should "count when a class, object or anonymous instance extends the port's trait or a variant" in {
    found("class Journal(inner: HttpFetch) extends HttpFetch { def get(url: String) = inner.get(url) }") shouldBe
      Map("port-bare-impl" -> Seq("Journal extends HttpFetch, not ForwardingHttpFetch"))
    found("object NoFetch extends tools.GetOnlyHttpFetch { def get(url: String) = \"\" }") shouldBe
      Map("port-bare-impl" -> Seq("NoFetch extends HttpFetch, not ForwardingHttpFetch"))
    found("object O { val f = new HttpFetch { def get(url: String) = url } }") shouldBe
      Map("port-bare-impl" -> Seq("an anonymous instance extends HttpFetch, not ForwardingHttpFetch"))
  }

  it should "not count over the forwarding base, nor for the port's own types, its transports and its fakes" in {
    found("class Journal(inner: HttpFetch) extends ForwardingHttpFetch with GetOnlyHttpFetch { }") shouldBe empty
    found("object O { val f = new ForwardingHttpFetch { } }") shouldBe empty
    found("trait GetOnlyHttpFetch extends HttpFetch") shouldBe empty
    found("abstract class ForwardingHttpFetch extends HttpFetch") shouldBe empty
    found("class RealHttpFetch extends HttpFetch with Logging") shouldBe empty
    found("class ConstantHttpFetch(body: String) extends HttpFetch") shouldBe empty
    found("class Paced(inner: HttpFetch) extends MemoizedHttpFetch(inner)") shouldBe empty
  }

  "a private transport" should "count when built outside a transport, by its qualified name too" in {
    found("class ZyteClient { private val c = HttpClient.newBuilder().build() }") shouldBe
      Map("private-transport" -> Seq("HttpClient.newBuilder outside HttpFetch's transports"))
    found("object O { def c = java.net.http.HttpClient.newHttpClient() }") shouldBe
      Map("private-transport" -> Seq("HttpClient.newHttpClient outside HttpFetch's transports"))
  }

  it should "not count inside a transport, nor for a client handed in" in {
    found("final class HttpTransport { private def build() = { val b = HttpClient.newBuilder(); b.build() } }") shouldBe empty
    found("class Sender(client: HttpClient) { def send(r: HttpRequest) = client.send(r, BodyHandlers.ofString()) }") shouldBe empty
  }

  "a client subclassing the port" should "count, over the bare trait or the forwarding base alike" in {
    found("class TmdbClient(inner: HttpFetch) extends ForwardingHttpFetch { }") shouldBe
      Map("port-subclass-client" -> Seq("TmdbClient subclasses HttpFetch: inject it"))
    found("class TmdbClient extends GetOnlyHttpFetch { def get(url: String) = url }").keySet shouldBe
      Set("port-bare-impl", "port-subclass-client")
  }

  it should "not count for a decorator, nor a client holding the port" in {
    found("class TimingHttpFetch(inner: HttpFetch) extends ForwardingHttpFetch { }") shouldBe empty
    found("class TmdbClient(http: HttpFetch) { def film(id: Int) = http.get(s\"/movie/$id\") }") shouldBe empty
  }

  "the measure" should "parse only sources naming a port's word, and key each kind by source" in {
    val sources = Seq(QualityReport.SourceFile("a/A.scala", "object A { val f = new HttpFetch { def get(u: String) = u } }"),
      QualityReport.SourceFile("a/B.scala", "this is no Scala at all {"))
    val measured = PortDecorators.measure(sources, ports)
    PortDecorators.rows(measured) shouldBe Seq("limit\tport-bare-impl\t0", "port-bare-impl\ta/A.scala\t1",
      "limit\tprivate-transport\t0", "limit\tport-subclass-client\t0")
    PortDecorators.explained(measured) shouldBe
      Seq("port-bare-impl\ta/A.scala\tfinding\ta/A.scala:1\tan anonymous instance extends HttpFetch, not ForwardingHttpFetch")
  }
}
