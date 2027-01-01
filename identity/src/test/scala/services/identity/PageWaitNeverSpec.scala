package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import models.Helios

/** A model run without venue pages to read waits on none. */
class PageWaitNeverSpec extends AnyFlatSpec with Matchers {
  "the wait that never waits" should "hold no listing's page unread or unattempted, whatever is asked for" in {
    val listing = FilmTable.listing(Helios, "Lalka")
    PageWait.Never.request(listing)
    (PageWait.Never.awaiting(listing), PageWait.Never.unattempted(listing)) shouldBe ((false, false))
  }
}
