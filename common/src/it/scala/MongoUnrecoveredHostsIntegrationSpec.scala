package integration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{MongoUnrecoveredHosts, UnrecoveredHosts}

import java.time.Instant
import ratchets.testsupport.ThePoint.thePoint

/** The breaker's unrecovered hosts in Mongo, per chain: what `InMemoryUnrecoveredHosts` keeps in one process, here kept
 *  for the worker's next boot. */
class MongoUnrecoveredHostsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {
  protected def databasePurpose: String = "http_unrecovered_hosts"

  "the unrecovered hosts" should "be kept per chain, refreshed in place, and forgotten when the host answers" in {
    val (scrape, enrich) = (new MongoUnrecoveredHosts(isolated.database, "scrape"), new MongoUnrecoveredHosts(isolated.database, "enrich"))
    val at = Instant.parse("2026-11-12T13:50:00Z")
    scrape.failed(UnrecoveredHosts.Host("kinoikar.mok-jar.pl", Some("SSLHandshakeException: PKIX"), at))
    scrape.failed(UnrecoveredHosts.Host("kinoikar.mok-jar.pl", Some("SSLHandshakeException: PKIX"), at.plusSeconds(300)))
    scrape.failed(UnrecoveredHosts.Host("bilety.kinoszczytno.pl", None, at))
    enrich.failed(UnrecoveredHosts.Host("restapi.helios.pl", Some("HttpTimeoutException"), at))

    // a new process's store over the same database reads what the last one left
    new MongoUnrecoveredHosts(isolated.database, "scrape").load() shouldBe Seq(
      UnrecoveredHosts.Host("bilety.kinoszczytno.pl", None, at),
      UnrecoveredHosts.Host("kinoikar.mok-jar.pl", Some("SSLHandshakeException: PKIX"), at.plusSeconds(300)))
    enrich.load().map(_.host) shouldBe Seq("restapi.helios.pl")

    scrape.recovered("kinoikar.mok-jar.pl")
    thePoint {
      scrape.load().map(_.host) shouldBe Seq("bilety.kinoszczytno.pl")
      enrich.load().map(_.host) shouldBe Seq("restapi.helios.pl")
    }
  }
}
