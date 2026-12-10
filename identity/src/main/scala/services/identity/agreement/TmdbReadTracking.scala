package services.identity.agreement

import models.{ImdbId, TmdbId}
import java.util.concurrent.atomic.AtomicReference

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
 * filing thread): the published reads are one `AtomicReference` value, never changed once published.
 */
final class TmdbReadTracking {
  import TmdbReadTracking.Reads
  private val reading = new AtomicReference(Reads())
  private val now     = new AtomicReference(Reads())

  /** An apply starts: nothing read yet. */
  def begin(): Unit = reading.set(Reads())
  /** The apply read TMDB's record of `tmdbId`. */
  def record(tmdbId: TmdbId): Unit = { val _ = reading.get.records.add(tmdbId) }
  /** The apply read TMDB's find of the IMDb id `imdbId`. */
  def find(imdbId: ImdbId): Unit = { val _ = reading.get.finds.add(AgreementStage.FindPrefix + imdbId.value) }
  /** The apply read TMDB's search `query`. */
  def queried(query: CandidateQuery): Unit = { val _ = reading.get.queried.add(query) }

  /** What the apply read is what [[reads]] answers by from now: the searches the last published apply read and this one
   *  did not. */
  def publish(): Iterable[CandidateQuery] = {
    val mine = reading.get
    now.getAndSet(mine).queried.asScala.filterNot(mine.queried.contains).toSeq
  }

  /** Did the last published apply read what a filing under `id` comes as — a search ([[Dependency.searchId]]), a find
   *  ([[AgreementStage.FindPrefix]]) or a record's day ([[AgreementStage.recordReadId]])? */
  def reads(id: String): Boolean = {
    val published = now.get
    id match {
      case _ if id.startsWith(Dependency.SearchPrefix) => Dependency.searchOf(id).exists(published.queried.contains)
      case _ if id.startsWith(AgreementStage.FindPrefix) => published.finds.contains(id)
      case _ => AgreementStage.recordOf(id).exists(film => published.records.contains(film))
    }
  }
}

object TmdbReadTracking {
  /** The reads of one apply: concurrent sets, filled while it runs and read-only once published. */
  private final case class Reads(records: java.util.Set[TmdbId] = java.util.concurrent.ConcurrentHashMap.newKeySet[TmdbId](),
                                  finds: java.util.Set[String] = java.util.concurrent.ConcurrentHashMap.newKeySet[String](),
                                  queried: java.util.Set[CandidateQuery] = java.util.concurrent.ConcurrentHashMap.newKeySet[CandidateQuery]())
}
