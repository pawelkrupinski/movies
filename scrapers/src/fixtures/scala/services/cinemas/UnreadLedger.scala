package services.cinemas

import services.cinemas.common.ListingLedger

/** The ledger of a spec that drives a scraper and reads no page outcome: a record into it is dropped. Production has no
 *  such default (`CinemaScraper.fetch` takes its ledger), so only a test source gets this one: the build pre-imports it
 *  there (`unreadLedgerForSpecs`). A spec that wants a ledger of its own opens one (`ListingReads.during`). An `implicit
 *  val`, because a pre-import (`-Yimports`) is a wildcard, which brings no `given`. */
object UnreadLedger {
  implicit val unreadLedger: ListingLedger = ListingLedger(_ => ())
}
