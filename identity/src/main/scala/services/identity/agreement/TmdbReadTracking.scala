package services.identity.agreement

import scala.jdk.CollectionConverters.*

import services.identity.vocabulary.{CandidateQuery, Dependency}

/**
 * What the agreement stage's takes read of TMDB afresh on every apply — its records, whether a search, the IMDb ids
 * found — outside any verdict's receipt: a filing of one must reach the stage as a filing a receipt read does
 * ([[AgreementStage.reads]]). The apply under way notes its reads ([[record]], [[find]], [[queried]]) from [[begin]] on;
 * [[publish]] makes them what [[reads]] answers by, until the next apply publishes its own.
 *
 * Concurrency: [[begin]] and [[publish]] run on the applying thread; [[record]], [[find]] and [[queried]] may be called
 * from the lookups the apply reads through, so the sets they fill are concurrent. [[reads]] is read from any thread (the
 * filing thread): the published sets are `@volatile` and never changed once published.
 */
final class TmdbReadTracking {
  private var recordsReading = java.util.concurrent.ConcurrentHashMap.newKeySet[Integer]()
  private var findsReading   = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()
  private var queriedReading = java.util.concurrent.ConcurrentHashMap.newKeySet[CandidateQuery]()
  @volatile private var recordsNow: java.util.Set[Integer] = java.util.Collections.emptySet()
  @volatile private var findsNow: java.util.Set[String]    = java.util.Collections.emptySet()
  @volatile private var queriedNow: java.util.Set[CandidateQuery] = java.util.Collections.emptySet()

  /** An apply starts: nothing read yet. */
  def begin(): Unit = {
    recordsReading = java.util.concurrent.ConcurrentHashMap.newKeySet[Integer]()
    findsReading = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()
    queriedReading = java.util.concurrent.ConcurrentHashMap.newKeySet[CandidateQuery]()
  }
  /** The apply read TMDB's record of `tmdbId`. */
  def record(tmdbId: Int): Unit = { val _ = recordsReading.add(tmdbId) }
  /** The apply read TMDB's find of the IMDb id `imdbId`. */
  def find(imdbId: String): Unit = { val _ = findsReading.add(AgreementStage.FindPrefix + imdbId) }
  /** The apply read TMDB's search `query`. */
  def queried(query: CandidateQuery): Unit = { val _ = queriedReading.add(query) }

  /** What the apply read is what [[reads]] answers by from now: the searches the last published apply read and this one
   *  did not. */
  def publish(): Iterable[CandidateQuery] = {
    val unread = queriedNow.asScala.filterNot(queriedReading.contains).toSeq
    recordsNow = recordsReading; findsNow = findsReading; queriedNow = queriedReading
    unread
  }

  /** Did the last published apply read what a filing under `id` comes as — any search ([[Dependency.QueryFiled]]), that
   *  one search ([[Dependency.searchId]]), a find ([[AgreementStage.FindPrefix]]) or a record's day
   *  ([[AgreementStage.recordReadId]])? */
  def reads(id: String): Boolean = id match {
    case Dependency.QueryFiled => !queriedNow.isEmpty
    case _ if id.startsWith(Dependency.SearchPrefix) => Dependency.searchOf(id).exists(queriedNow.contains)
    case _ if id.startsWith(AgreementStage.FindPrefix) => findsNow.contains(id)
    case _ => AgreementStage.recordOf(id).exists(film => recordsNow.contains(film))
  }
}

