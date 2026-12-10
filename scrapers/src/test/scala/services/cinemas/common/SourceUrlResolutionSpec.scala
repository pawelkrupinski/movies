package services.cinemas.common

import models.{Cinema, CinemaMovie, KinoTatry, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.ExecutionContext

class SourceUrlResolutionSpec extends AnyFlatSpec with Matchers {

  private def resolving(venue: Cinema, resolve: () => Option[String]): CinemaScraper = new CinemaScraper {
    val cinema: Cinema                                         = venue
    def fetch()(using ledger: ListingLedger): Seq[CinemaMovie] = Seq.empty
    def scrapeHosts: Set[String]                               = Set.empty
    override def sourceUrlResolving: Option[SourceUrlResolving] =
      Some(new SourceUrlResolving { val cinema: Cinema = venue; def resolveSourceUrl(): Option[String] = resolve() })
  }

  "SourceUrlResolution" should "keep the other venues' links when one venue's resolve throws" in {
    val ok     = resolving(Multikino, () => Some("https://example.org/multikino"))
    val broken = resolving(KinoTatry, () => throw new IllegalStateException("upstream changed"))
    val urls   = new SourceUrlResolution(ExecutionContext.parasitic).resolveAll(Seq(broken, ok))
    urls shouldBe Map(Multikino.displayName -> "https://example.org/multikino")
  }
}
