package services.cinemas.proof

import java.nio.file.{Files, Paths}
import java.time.LocalDate

import scala.jdk.CollectionConverters.*
import scala.util.Try

import clients.tools.FixtureFile
import models.{TimeZones, UsRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.de.{ArsenalBerlinClient, FrozenArsenalBerlinClient}
import services.cinemas.roster.{ChainDirectory, FrozenChainDirectory, RosterAuditFixtures}
import services.cinemas.us.{FrozenSquarespaceEventsClient, SquarespaceEventsClient}
import tools.Equivalence

/** The wire-class readers of Arsenal, Squarespace events and ChainDirectory read every recorded body, and every one-value mutation of
 *  it, as the hand-lookup readers they replaced did (their frozen copies). Deleted once it has run. */
class JsonClassesRest1ProofSpec extends AnyFlatSpec with Matchers {
  private def fixtures(dir: String): Seq[String] = {
    val files = Files.walk(Paths.get(dir)).iterator.asScala.filter(Files.isRegularFile(_)).toSeq
    files.map(f => FixtureFile.read(f.toString))
  }
  private def outcome[A](result: => A): Seq[String] = Seq(Try(result).fold(e => s"threw ${e.getClass.getSimpleName}", _.toString))

  "ArsenalBerlin" should "read every calendar page and mutation as before" in {
    val today = LocalDate.of(2026, 12, 14)
    val m     = JsonMutations(fixtures("test/resources/fixtures/arsenal-berlin/www.arsenal-berlin.de/api/v1/search/calendar"),
      Seq("content", "colPos0", "data", "documents", "pagination", "numberOfPages", "list", "results", "title", "location", "dateText", "movieTitles",
        "director", "country", "year", "playingTime", "languageVersion", "salesUrl", "url", "image", "src"))
    val v = Equivalence.assertEquivalent[m.Variant](m.all, x => outcome(FrozenArsenalBerlinClient.parsePage(m.text(x), today)),
      x => outcome(ArsenalBerlinClient.parsePage(m.text(x), today)), minimum = 100)
    info(s"arsenal: ${v.compared} compared, ${v.distinct} distinct readings, ${v.mismatched} mismatched")
  }

  "SquarespaceEvents" should "read the recorded collection and mutations as before" in {
    val today  = LocalDate.of(2026, 10, 12)
    val acme   = UsRoster.byDisplayName("ACME Screening Room Lambertville")
    val m      = JsonMutations(fixtures("test/resources/fixtures/squarespace"), Seq("upcoming", "title", "body", "assetUrl", "excerpt", "fullUrl", "startDate"))
    val v = Equivalence.assertEquivalent[m.Variant](m.all, x => outcome(FrozenSquarespaceEventsClient.parse(m.text(x), "https://s.test", acme, TimeZones.UsEastern, today)),
      x => outcome(SquarespaceEventsClient.parse(m.text(x), "https://s.test", acme, TimeZones.UsEastern, today)), minimum = 50)
    info(s"squarespace: ${v.compared} compared, ${v.distinct} distinct readings, ${v.mismatched} mismatched")
  }

  "ChainDirectory" should "read the recorded venue lists and mutations as before" in {
    val keys  = Seq("id", "city", "street", "latitude", "longitude", "body", "cinemas", "addressInfo", "address1", "result", "cinemaId", "cinemaName")
    val pairs = Seq(
      (RosterAuditFixtures.HeliosCinemas, FrozenChainDirectory.Helios, ChainDirectory.Helios),
      (RosterAuditFixtures.CinemaCityCinemas, FrozenChainDirectory.CinemaCity, ChainDirectory.CinemaCity),
      (RosterAuditFixtures.MultikinoCinemas, FrozenChainDirectory.Multikino, ChainDirectory.Multikino))
    pairs.foreach { (fixture, frozen, current) =>
      val m = JsonMutations(Seq(RosterAuditFixtures.page(fixture)), keys)
      val v = Equivalence.assertEquivalent[m.Variant](m.all, x => outcome(frozen.parse(m.text(x)).toSeq.sortBy(_._1.toString)),
        x => outcome(current.parse(m.text(x)).toSeq.sortBy(_._1.toString)), minimum = 30)
      info(s"${current.name}: ${v.compared} compared, ${v.distinct} distinct readings, ${v.mismatched} mismatched")
    }
  }
}
