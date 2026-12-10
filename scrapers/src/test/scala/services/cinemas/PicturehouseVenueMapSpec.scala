package services.cinemas

import clients.tools.FakeHttpFetch
import java.time.LocalDate

import models.Cinema
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.{PicturehouseCinemaId, PicturehouseClient}

import scala.io.{Codec, Source}
import scala.util.Using

/** `docs/venue-maps/PICTUREHOUSE-VENUE-MAP.tsv` is a capture of Picturehouse's own cinema list; the catalogue wires
 *  exactly the cinemas it names, each to the venue the map says (as `OdeonVenueMapSpec` does for Odeon). */
class PicturehouseVenueMapSpec extends AnyFlatSpec with Matchers {

  private val catalog = new CinemaScraperCatalog(new FakeHttpFetch("multikino"), models.VenueClock.fixedOn(LocalDate.of(2026, 12, 3)), tools.SpecClock.Pinned)

  private val wired: Map[PicturehouseCinemaId, Cinema] =
    catalog.byCity.values.flatten.collect { case p: PicturehouseClient => p.cinemaId -> p.cinema }.toMap

  private val roster: Map[PicturehouseCinemaId, String] =
    Using.resource(Source.fromFile("docs/venue-maps/PICTUREHOUSE-VENUE-MAP.tsv")(using Codec.UTF8)) { source =>
      source.getLines().filterNot(line => line.startsWith("#") || line.trim.isEmpty)
        .map(_.split("\t", -1)).collect { case Array(id, _, caseObject) if caseObject != "UNMATCHED" => PicturehouseCinemaId(id) -> caseObject }.toMap
    }

  "Every wired Picturehouse cinema id" should "be in the captured cinema list, and the other way round" in {
    wired.keySet shouldBe roster.keySet
  }

  it should "be wired to the venue the map names" in {
    wired.collect { case (id, cinema) if roster(id) != cinema.toString => s"$id wired to $cinema, map says ${roster(id)}" } shouldBe empty
  }
}
