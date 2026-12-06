package services.cinemas.common

/** Where one scrape attempt's page failures go ([[ListingReads]]): a value passed down every frame of the scrape as a
 *  context parameter (`using ListingLedger`), never kept per thread. Opened by [[ListingReads.during]]; recorded into by
 *  the walks through [[ListingReads.pageFailed]]. A function under an opaque name, so it is no ambient
 *  `Throwable => Unit` given, and a client naming it takes on no collaborator: the ledger's state lives in `during`. */
opaque type ListingLedger = Throwable => Unit

object ListingLedger {
  def apply(record: Throwable => Unit): ListingLedger = record

  /** The ledger of a scrape no wrapper opened one for (`CinemaScraper.fetch`'s default: a spec driving a client, a
   *  diagnostic): its page outcomes are read by no one, so a record is dropped. */
  val Unread: ListingLedger = _ => ()

  extension (ledger: ListingLedger) private[common] def record(failure: Throwable): Unit = ledger(failure)
}
