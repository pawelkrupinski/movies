package services.scrapes

import _root_.tools.{Equivalence, JsonText}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.WireMutations.{mutations, reading}
import services.scrapes.OwnSiteWire.given

import java.nio.file.{Files, Paths}

/** The DTO rewrite of the closure notices and the venue websites list reads each checked-in file, and every one-value mutation of it,
 *  as the hand lookups did ([[OwnSiteNoticesFrozen]]). Delete this and the frozen copy once landed. */
class OwnSiteWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private def corpus(resource: String): Seq[String] = {
    val text = Files.readString(Paths.get("worker", "src", "main", "resources", resource))
    JsonText.parsed(text).toSeq.flatMap(mutations(_).map(Json.stringify)) :+ text :+ "[]" :+ "null" :+ "{}" :+ "" :+ """{"closure":[1],"parked":[]}"""
  }

  "closure-notices.json" should "read as the hand lookups did, whatever one value of it holds" in {
    val verdict = Equivalence.assertEquivalent(corpus("closure-notices.json"),
      (b: String) => Seq(reading("notices")(OwnSiteNoticesFrozen.notices(b))),
      (b: String) => Seq(reading("notices")(Json.parse(b).as[OwnSiteEvidence.Notices])), minimum = 50, show = _.take(120))
    info(s"notices: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "venue-websites.json" should "read as the hand lookups did, whatever one value of it holds" in {
    val verdict = Equivalence.assertEquivalent(corpus("venue-websites.json"),
      (b: String) => Seq(reading("websites")(OwnSiteNoticesFrozen.websites(b))),
      (b: String) => Seq(reading("websites")(VenueWebsites.listed(Json.parse(b).as[Map[String, OwnSiteWire.Website]]))), minimum = 50, show = _.take(120))
    info(s"websites: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
