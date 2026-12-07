package services.cinemas.common

/** Where one scrape attempt's page failures go ([[ListingReads]]): a value passed down every frame of the scrape as a
 *  context parameter (`using ListingLedger`), never kept per thread. Opened by [[ListingReads.during]]; recorded into by
 *  the walks through [[ListingReads.pageFailed]]. There is no default: a call that forgets the ledger does not compile, rather
 *  than silently drop a page failure (a spec drives a client with `services.cinemas.UnreadLedger`). A function under an opaque name, so it is no ambient
 *  `Throwable => Unit` given, and a client naming it takes on no collaborator: the ledger's state lives in `during`. */
opaque type ListingLedger = Throwable => Unit

object ListingLedger {
  def apply(record: Throwable => Unit): ListingLedger = record

  extension (ledger: ListingLedger) private[common] def record(failure: Throwable): Unit = ledger(failure)
}
