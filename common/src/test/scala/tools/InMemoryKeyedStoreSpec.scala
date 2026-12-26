package tools

import java.time.Clock

/** [[KeyedStoreContract]] over the in-memory documents: the unit-test half of the behaviour the integration spec also holds Mongo's to. */
class InMemoryKeyedStoreSpec extends KeyedStoreContract {
  protected lazy val clock: Clock = SpecClock.Pinned

  protected def implementations: Seq[(String, Option[DocumentExpiry] => StoreDocuments)] =
    Seq("InMemoryStoreDocuments" -> (e => e.fold(new InMemoryStoreDocuments())(InMemoryStoreDocuments.expiring(_, clock))))
}
