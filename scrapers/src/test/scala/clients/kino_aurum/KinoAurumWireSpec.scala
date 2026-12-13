package clients.kino_aurum

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{KinoAurumClient, KinoAurumWire}

class KinoAurumWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoAurumWire.Collection]

  "KinoAurumWire.Collection reads" should "decode the recorded Firestore collection" in {
    val collection = decode(new FakeHttpFetch("kino-aurum").get(KinoAurumClient.SeanseUrl))
    collection.documents should not be empty
    all(collection.documents.map(_.title)) should not be empty
  }

  it should "decode a document with every optional field missing, and an answer with no documents" in {
    decode("""{"documents":[{}]}""").documents shouldBe Seq(KinoAurumWire.Document(None, None, None, None, Seq.empty))
    decode("{}").documents shouldBe empty
  }

  it should "read the wrapped values, trimming the title and hall and dropping blank or mistyped labels (a non-object document decodes empty)" in {
    val json =
      """{"documents":[7,{"fields":{"film_tytul":{"stringValue":" T "},"data":{"stringValue":"2026-06-01"},"godzina":{"integerValue":"5"},
        |"sala":{"stringValue":" "},"typ":{"arrayValue":{"values":[{"stringValue":" 2D "},{"stringValue":""},3,{"x":1}]}}}}]}""".stripMargin
    decode(json).documents.tail shouldBe Seq(KinoAurumWire.Document(Some("T"), Some("2026-06-01"), None, None, Seq("2D")))
  }
}
