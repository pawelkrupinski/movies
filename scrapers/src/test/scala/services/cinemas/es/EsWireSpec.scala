package services.cinemas.es

import clients.tools.FixtureFile
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** The wire DTOs of the Spanish parsers: a recorded body decodes, a body missing its optional fields still decodes, a mistyped field reads as absent. */
class EsWireSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val taquilla = "test/resources/fixtures/taquilla/www.taquilla.com/json2/search"
  private val ocine    = "test/resources/fixtures/ocine/tickets.ocinegirona.es/api/v1"

  "TaquillaWire" should "decode the recorded calendar and a recorded day" in {
    import TaquillaWire.given
    Json.parse(FixtureFile.read(s"$taquilla/calendar.ba39d1e3")).as[TaquillaWire.Calendar].counts.value should not be empty
    val day = Json.parse(FixtureFile.read(s"$taquilla/events.382f2e5f")).as[TaquillaWire.Day]
    day.events.value.flatMap(_.mainEntityId) should not be empty
    day.events.value.flatMap(_.sessions).flatMap(_.time) should not be empty
    day.entities.values.flatMap(_.info).flatMap(_.duration) should not be empty
  }

  it should "decode a body with every optional field missing, and read a mistyped field as absent" in {
    import TaquillaWire.given
    Json.parse("{}").as[TaquillaWire.Day] shouldBe TaquillaWire.Day(None, Map.empty)
    Json.parse("[]").as[TaquillaWire.Calendar] shouldBe TaquillaWire.Calendar(None)
    Json.parse("""{"objects":[]}""").as[TaquillaWire.Calendar] shouldBe TaquillaWire.Calendar(Some(Map.empty))
    Json.parse("""{"objects":{"2026-12-15":2,"2026-12-16":"x"}}""").as[TaquillaWire.Calendar].counts.value shouldBe Map("2026-12-15" -> BigDecimal(2))
    val day = Json.parse("""{"objects":[{"main_entity_id":"x","entity_name":" A ","datetime":20,"sessions":[{"time":"10:00","p":[{"sell_link":"-"},{"sell_link":"u"}]}]}],"entity_map":[]}""").as[TaquillaWire.Day]
    day.events.value.map(e => (e.mainEntityId, e.entityName, e.datetime)) shouldBe Seq((None, Some("A"), Some("20")))
    day.events.value.head.sessions.map(_.sellLink) shouldBe Seq(Some("u"))
    day.entities shouldBe Map.empty
  }

  "OcineWire" should "decode the recorded cartelera and a film" in {
    import OcineWire.given
    Json.parse(FixtureFile.read(s"$ocine/sessions.bcc6ab86")).as[OcineWire.Cartelera].pelicules.flatMap(_.id) should not be empty
    val film = Json.parse(FixtureFile.read(s"$ocine/pelicula/10311.fce4f0fd")).as[OcineWire.Film]
    film.id.value shouldBe 10311L
    film.titol should not be empty
  }

  it should "decode a film with every optional field missing, and a body without a pelicules array not at all" in {
    import OcineWire.given
    Json.parse("{}").as[OcineWire.Film] shouldBe OcineWire.Film(None, None, None, None, None, None, None, None, None, None, None, None, None, None, OcineWire.Variant(Nil, Nil), Nil)
    Json.parse("""{"propietatsDesc":["a",1],"sessions":[{"data":5,"planificacio":"p"}]}""").as[OcineWire.Film].own shouldBe OcineWire.Variant(Nil, Seq(OcineWire.Session(None, None, None, None)))
    Json.parse("{}").asOpt[OcineWire.Cartelera] shouldBe None
  }

  "ArtesieteWire" should "read a number as its digits and a placeholder as absent" in {
    val sessions = Json.parse("""[{"ID_Espectaculo":12,"Titulo":" T ","Cartel":"-","VentaRemota":1},7]""").as[Seq[ArtesieteWire.Session]](using ArtesieteWire.sessionsReads)
    sessions.head.idEspectaculo shouldBe Some("12")
    sessions.head.titulo shouldBe Some("T")
    sessions.head.cartel shouldBe None
    sessions.head.ventaRemota shouldBe Some("1")
    Json.parse("{}").asOpt[Seq[ArtesieteWire.Session]](using ArtesieteWire.sessionsReads) shouldBe None
  }
}
