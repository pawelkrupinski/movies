package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.WireMutations.{corpusOf, files, reading}

import java.nio.file.Paths

/** The DTO rewrite of [[VistaParser]] reads every recorded ocapi body, and every one-value mutation of it, as the hand lookups did. Delete with its frozen copy once landed. */
class VistaWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val sites  = Seq("017", "SOH1", "BLO1", "CAM1").map(VistaSiteId(_))
  private val cinema = UkRoster("OdeonBirminghamNewStreet")

  private def bodies = corpusOf(files(Paths.get("test/resources/fixtures/odeon")) ++ files(Paths.get("test/resources/fixtures/curzon"))) ++ Seq("[]", "{}", "null", "[1]", """{"showtimes":{}}""")

  private trait Reader {
    def sites(body: String): Seq[VistaParser.VistaSite]
    def dates(body: String, site: VistaSiteId): Seq[java.time.LocalDate]
    def showtimes(body: String, site: VistaSiteId): Seq[models.CinemaMovie]
  }

  private def current(chain: VistaChain): Reader = {
    val parser = new VistaParser(chain)
    new Reader {
      def sites(body: String)                         = parser.parseSites(body)
      def dates(body: String, site: VistaSiteId)      = parser.parseScreeningDates(body, site)
      def showtimes(body: String, site: VistaSiteId)  = parser.parseShowtimes(body, cinema, site)
    }
  }

  private def frozen(chain: VistaChain): Reader = {
    val parser = new VistaParserFrozen(chain)
    new Reader {
      def sites(body: String)                         = parser.parseSites(body)
      def dates(body: String, site: VistaSiteId)      = parser.parseScreeningDates(body, site)
      def showtimes(body: String, site: VistaSiteId)  = parser.parseShowtimes(body, cinema, site)
    }
  }

  private def readings(readerOf: VistaChain => Reader)(body: String): Seq[String] =
    Seq(VistaChain.Odeon, VistaChain.Curzon).flatMap { chain =>
      val reader = readerOf(chain)
      reading("sites")(reader.sites(body)) +: sites.flatMap(site =>
        Seq(reading(s"dates $site")(reader.dates(body, site)), reading(s"showtimes $site")(reader.showtimes(body, site))))
    }

  "VistaParser" should "read as the hand lookups did, whatever one value of a recorded body holds" in {
    val verdict = Equivalence.assertEquivalent(bodies, readings(frozen), readings(current), minimum = 50, show = _.take(120))
    info(s"vista: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
