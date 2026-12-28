package services.readmodel

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}

import scala.collection.mutable

import models.{CardId, CityScreening, ResolvedMovie, ScreeningId}

/**
 * In-memory [[ReadModelReader]] + [[ReadModelWriter]] for tests — full
 * read/write/watch semantics without a real Mongo cluster. Mirrors
 * `InMemoryMovieRepository`: every write is recorded (for write-through assertions)
 * and notified to any registered watcher, standing in for Mongo's change
 * stream (including deletes, which the read-model stream does deliver).
 *
 * Stream liveness is modelled too: `watch*` hands back a [[StreamSubscription]]
 * whose `live` flips false on close or via [[failMovieStream]] /
 * [[failScreeningStream]], so a test can drive the consumer's stream-died
 * fallback. `findAll*Calls` count the full reloads for asserting the backstop
 * skips them while the model is consistent.
 *
 * The change HISTORY is modelled as Mongo's is: a watch opened with no checkpoint
 * sees only writes made after it, and one opened from a [[StreamCheckpoint]] (a
 * position in the history) first replays every write since — each upsert with the
 * document as it is NOW, or not at all if it is gone since, as `UPDATE_LOOKUP` does.
 */
open class InMemoryReadModelRepository extends ReadModelReader with ReadModelWriter {

  private val moviesStore     = mutable.LinkedHashMap.empty[String, ResolvedMovie]
  private val screeningsStore = mutable.LinkedHashMap.empty[String, CityScreening]
  private val serial          = new tools.concurrent.SerialRunner

  val movieUpserts     = mutable.ListBuffer.empty[ResolvedMovie]
  val movieDeletes     = mutable.ListBuffer.empty[String]
  val screeningUpserts = mutable.ListBuffer.empty[CityScreening]
  val screeningDeletes = mutable.ListBuffer.empty[String]
  // Combined, in-order log of every write — lets a test assert ordering across
  // the two collections (e.g. movie-document-before-its-screenings). Entries:
  // "movie:<id>", "screening:<id>", "del-movie:<id>", "del-screening:<id>".
  val writeOrder       = mutable.ListBuffer.empty[String]

  // Every write, in order: which collection (`movies` = true for web_movies), the id, and
  // whether it was a delete.
  private final case class Change(movies: Boolean, id: String, deleted: Boolean)
  private val history = mutable.ArrayBuffer.empty[Change]

  val findAllMoviesCalls     = new AtomicInteger(0)
  val findAllScreeningsCalls = new AtomicInteger(0)

  private val movieWatcher     = new AtomicReference[Option[(ResolvedMovie => Unit, String => Unit)]](None)
  private val screeningWatcher = new AtomicReference[Option[(CityScreening => Unit, String => Unit)]](None)
  private val movieStreamLive     = new AtomicBoolean(false)
  private val screeningStreamLive = new AtomicBoolean(false)

  /** Simulate the change stream terminally ending, as Mongo's does when an outage outlasts the
   *  driver's one resume: it reports `live == false` and delivers nothing more. */
  def failMovieStream():     Unit = { movieStreamLive.set(false); movieWatcher.set(None) }
  def failScreeningStream(): Unit = { screeningStreamLive.set(false); screeningWatcher.set(None) }
  /** How many watches were opened, per collection — a consumer re-opening a dead stream opens another. */
  val movieWatchesOpened     = new AtomicInteger(0)
  val screeningWatchesOpened = new AtomicInteger(0)

  def enabled: Boolean = true

  def findAllMovies():     Seq[ResolvedMovie]  = { findAllMoviesCalls.incrementAndGet();     serial.run(moviesStore.values.toSeq) }
  def findAllScreenings(): Seq[CityScreening]  = { findAllScreeningsCalls.incrementAndGet(); serial.run(screeningsStore.values.toSeq) }

  // Id-only projections mirror Mongo's server-side `{_id}` / `{_id, filmId}`
  // projection: they read ids WITHOUT decoding (or counting) a full reload, so the
  // reconcile prune's lightweight path is faithfully exercised — a test can assert
  // the prune never triggers a full `findAll*`.
  /** For specs: the store cannot fail, so the checked reads' answers, unwrapped. */
  def findAllMovieIds(): Seq[CardId]             = findAllMovieIdsChecked().required
  def findAllScreeningRefs(): Seq[ScreeningRef] = findAllScreeningRefsChecked().required

  override def findAllMovieIdsChecked(): tools.ReadOutcome[Seq[CardId]] =
    tools.ReadOutcome.Answered(serial.run(moviesStore.keys.map(CardId(_)).toSeq))
  override def findAllScreeningRefsChecked(): tools.ReadOutcome[Seq[ScreeningRef]] =
    tools.ReadOutcome.Answered(serial.run(screeningsStore.values.map(s => ScreeningRef(s._id, s.filmId)).toSeq))

  // Two reads by id, like Mongo's — not the whole-collection reads the trait's default derives
  // it from, which would count as full reloads.
  override def findCard(id: CardId): tools.ReadOutcome[StoredCard] = serial.run {
    tools.ReadOutcome.Answered(StoredCard(moviesStore.get(id.value), screeningsStore.values.filter(_.filmId == id).toSeq))
  }

  def countMovies():     tools.ReadOutcome[Long] = tools.ReadOutcome.Answered(serial.run(moviesStore.size.toLong))
  def countScreenings(): tools.ReadOutcome[Long] = tools.ReadOutcome.Answered(serial.run(screeningsStore.size.toLong))

  // Each document as the read model's collections would hand it back: written through their codec to BSON and read
  // again (`tools.BsonRoundTrip`); the watchers get that, as the change stream decodes the stored document.
  private val storedMovie     = tools.BsonRoundTrip.throughCodec(ReadModelCodecs.registry.get(classOf[ResolvedMovie]))
  private val storedScreening = tools.BsonRoundTrip.throughCodec(ReadModelCodecs.registry.get(classOf[CityScreening]))

  def upsertMovie(written: ResolvedMovie): Unit = {
    val m = storedMovie(written)
    val _ = serial.run { moviesStore(m._id.value) = m; movieUpserts += written; writeOrder += s"movie:${m._id}"; history += Change(movies = true, m._id.value, deleted = false) }
    movieWatcher.get.foreach { case (onUpsert, _) => onUpsert(m) }
  }

  def deleteMovie(card: CardId): Unit = {
    val id = card.value
    val _ = serial.run { moviesStore -= id; movieDeletes += id; writeOrder += s"del-movie:$id"; history += Change(movies = true, id, deleted = true) }
    movieWatcher.get.foreach { case (_, onDelete) => onDelete(id) }
  }

  def upsertScreening(written: CityScreening): Unit = {
    val s = storedScreening(written)
    val _ = serial.run { screeningsStore(s._id.value) = s; screeningUpserts += written; writeOrder += s"screening:${s._id}"; history += Change(movies = false, s._id.value, deleted = false) }
    screeningWatcher.get.foreach { case (onUpsert, _) => onUpsert(s) }
  }

  def deleteScreening(screening: ScreeningId): Unit = {
    val id = screening.value
    val _ = serial.run { screeningsStore -= id; screeningDeletes += id; writeOrder += s"del-screening:$id"; history += Change(movies = false, id, deleted = true) }
    screeningWatcher.get.foreach { case (_, onDelete) => onDelete(id) }
  }

  def streamCheckpoint(): tools.ReadOutcome[StreamCheckpoint] =
    tools.ReadOutcome.Answered(StreamCheckpoint(serial.run(history.size.toLong)))

  def watchMovies(onUpsert: ResolvedMovie => Unit, onDelete: CardId => Unit, from: Option[StreamCheckpoint]): Option[StreamSubscription] = {
    movieWatchesOpened.incrementAndGet()
    val onDeleteId = (id: String) => onDelete(CardId(id))
    replay(from, movies = true, moviesStore, onUpsert, onDeleteId)
    movieWatcher.set(Some((onUpsert, onDeleteId)))
    movieStreamLive.set(true)
    Some(subscription(movieStreamLive, { movieWatcher.set(None) }))
  }

  def watchScreenings(onUpsert: CityScreening => Unit, onDelete: ScreeningId => Unit, from: Option[StreamCheckpoint]): Option[StreamSubscription] = {
    screeningWatchesOpened.incrementAndGet()
    val onDeleteId = (id: String) => onDelete(ScreeningId(id))
    // Served rows, as the Mongo stream's server-side projection delivers them.
    val onServedUpsert = (row: CityScreening) => onUpsert(ServedScreening(row))
    replay(from, movies = false, screeningsStore, onServedUpsert, onDeleteId)
    screeningWatcher.set(Some((onServedUpsert, onDeleteId)))
    screeningStreamLive.set(true)
    Some(subscription(screeningStreamLive, { screeningWatcher.set(None) }))
  }

  /** Deliver one collection's writes since `from`, each upsert as the document stands now. */
  private def replay[T](from: Option[StreamCheckpoint], movies: Boolean, store: mutable.Map[String, T],
                        onUpsert: T => Unit, onDelete: String => Unit): Unit =
    from.foreach { checkpoint =>
      val since = serial.run(history.drop(checkpoint.value.toInt).filter(_.movies == movies)
        .map(change => (change, if change.deleted then None else store.get(change.id))).toSeq)
      since.foreach { case (change, now) => if change.deleted then onDelete(change.id) else now.foreach(onUpsert) }
    }

  private def subscription(liveFlag: AtomicBoolean, onClose: => Unit): StreamSubscription =
    new StreamSubscription {
      override def live: Boolean = liveFlag.get()
      override def close(): Unit = { liveFlag.set(false); onClose }
    }

  def close(): Unit = ()
}
