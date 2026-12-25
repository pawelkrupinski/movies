package services.identity.adapters

import services.lookupfill.TmdbNormalizer
import services.tmdb.{HistoryTmdbDocuments, InMemoryIdentityHistory, InMemoryTmdbDocuments, KeptFailures, TmdbStore}
import tools.{MutableClock, TestWiring}

/**
 * The TMDB store and its filings as the identity history records them, in memory under build `b1`: a clock to move, the
 * history, the documents written through it, the store over them and the normalizer filing answers into the store.
 */
abstract class HistoryWorld {
  val clock      = new MutableClock(TestWiring.FixedInstant)
  val history    = new InMemoryIdentityHistory
  val docs       = new HistoryTmdbDocuments(new InMemoryTmdbDocuments, history, clock, "b1")
  val store      = new TmdbStore(docs, clock, history = history, build = "b1", feed = new services.tmdb.FiledAnswerFeed)
  val normalizer = new TmdbNormalizer(store, failures = new KeptFailures(history, clock, "b1"), bodies = new _root_.tools.JsonBodies)
}
