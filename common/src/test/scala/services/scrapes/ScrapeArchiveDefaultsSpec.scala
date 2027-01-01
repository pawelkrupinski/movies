package services.scrapes

import models.ArchivedScrape
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ScanOutcome

/** What an archive answers where it holds nothing, and what a read that stopped short is not allowed to pass for. */
class ScrapeArchiveDefaultsSpec extends AnyFlatSpec with Matchers {

  "The archive where none is wired" should "be disabled and hold nothing" in {
    val none = ScrapeArchiveRepository.empty
    none.enabled shouldBe false
    none.contentStamps() shouldBe Map.empty
    none.findAll() shouldBe Nil
  }

  "The in-memory archive" should "be enabled" in {
    new InMemoryScrapeArchiveRepository().enabled shouldBe true
  }

  "Every archived scrape" should "be no rows at all when the scan stopped short, never the partial archive" in {
    val stopped = new InMemoryScrapeArchiveRepository {
      override def scan(consume: Seq[ArchivedScrape] => Unit): ScanOutcome = ScanOutcome.Incomplete(new IllegalStateException("cursor died"))
    }
    stopped.findAll() shouldBe Nil
  }
}
