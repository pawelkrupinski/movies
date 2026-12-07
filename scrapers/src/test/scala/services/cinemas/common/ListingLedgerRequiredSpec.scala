package services.cinemas.common

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A call that forgets the ledger of its scrape does not compile, so a page failure is never dropped by omission: the
 * scrape contract's methods that take one have no default for it. (A spec source has the unread ledger pre-imported --
 * `UnreadLedger` -- so a snippet type-checked here would find it; the compiler's own default-argument getters, which
 * exist exactly when a default does, are what is read instead.)
 */
class ListingLedgerRequiredSpec extends AnyFlatSpec with Matchers {

  private val LedgerTakers = Seq("fetch", "planChunks", "planSchedule", "fetchChunk")

  private def defaultsOf(contract: Class[?]): Seq[String] =
    contract.getMethods.map(_.getName).filter(name => LedgerTakers.exists(taker => name.startsWith(s"$taker$$default"))).toSeq.sorted

  "CinemaScraper" should "give no default to the ledger fetch takes" in {
    defaultsOf(classOf[CinemaScraper]) shouldBe empty
  }

  "ChunkedCinemaScraper" should "give no default to the ledger its plan and chunk reads take" in {
    defaultsOf(classOf[ChunkedCinemaScraper]) shouldBe empty
  }
}
