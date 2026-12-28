package services.movies

import models.FilmId

import java.time.Instant
import java.util.concurrent.{ConcurrentHashMap, CopyOnWriteArrayList}

import scala.jdk.CollectionConverters.*

/**
 * The in-memory store both side-collection fakes ARE: `filmId -> (slotKey -> row)` in
 * a concurrent map, one atomic `compute` per mutation, with a change ring that fires only for a genuine change.
 *
 * [[InMemoryScreeningsRepository]] and [[InMemorySlotsRepository]] differ only in the row
 * type, and the rule they both owe their trait — "a no-op write does NOT ring", mirroring
 * the Mongo stores' write guards ([[SlotKeyed.changedRows]], the point read in
 * `upsertSlot`) — is the kind of thing that drifts when it is written twice. The slots
 * fake had, in fact, no ring at all before `movie_slots` grew a cursor. Each mutation
 * answers whether it changed anything and rings only then, OUTSIDE the `compute`.
 *
 * Each row also carries the instant it last genuinely CHANGED, the `at` its writer passes — the
 * in-memory twin of the Mongo rows' `updatedAt`, which the same no-op guards leave alone.
 *
 * Each row is kept as its Mongo store would hand it back: `stored(filmId, slotKey, row)` writes it through the store's
 * codec to BSON and reads it back ([[tools.BsonRoundTrip]]), before the no-op guard compares it.
 *
 */
final class InMemorySlotRows[A](stored: (FilmId, String, A) => A)(using CanEqual[A, A]) {
  import InMemorySlotRows.FilmRows

  // One immutable value per film (its rows and each row's last-change instant), changed only through
  // `byFilm.compute`: a film's rows and stamps move together, atomically, and no lock is taken here.
  private val byFilm    = new ConcurrentHashMap[FilmId, FilmRows[A]]()
  private val listeners = new CopyOnWriteArrayList[FilmId => Unit]()

  def forFilm(filmId: FilmId): Map[String, A] = Option(byFilm.get(filmId)).fold(Map.empty[String, A])(_.rows)

  def all(): Map[FilmId, Map[String, A]] = byFilm.asScala.map { case (filmId, film) => filmId -> film.rows }.toMap

  /** Change `filmId`'s entry by `change` (its current entry, `None` when absent, to the next one; `None` removes it),
   *  answering whether the rows genuinely changed, and ring if so. */
  private def mutate(filmId: FilmId)(change: Option[FilmRows[A]] => Option[FilmRows[A]]): Unit = {
    var changed = false
    byFilm.compute(filmId, (_, current) => {
      val before = Option(current)
      val after  = change(before)
      changed = before.map(_.rows).getOrElse(Map.empty) != after.map(_.rows).getOrElse(Map.empty)
      after.orNull
    })
    ringIf(filmId, changed)
  }

  private def nonEmpty(film: FilmRows[A]): Option[FilmRows[A]] = Option.when(film.rows.nonEmpty)(film)

  /** Set a film's rows to EXACTLY `rows` — an empty map removes the film. */
  def replaceFilm(filmId: FilmId, written: Map[String, A], at: Instant): Unit = {
    val rows = written.map { case (k, row) => k -> stored(filmId, k, row) }
    mutate(filmId)(before => nonEmpty(before.getOrElse(FilmRows.empty[A]).replacedBy(rows, at)))
  }

  def upsert(filmId: FilmId, slotKey: String, written: A, at: Instant): Unit = {
    val row = stored(filmId, slotKey, written)
    mutate(filmId) { before =>
      val current = before.getOrElse(FilmRows.empty[A])
      if current.rows.get(slotKey).contains(row) then before else Some(current.put(slotKey, row, at))
    }
  }

  /** Replace an EXISTING row with `f` of it; an absent row stays absent. */
  def updateIfPresent(filmId: FilmId, slotKey: String, at: Instant)(f: A => A): Unit =
    mutate(filmId)(before => FilmRows.replacedIfPresent(before, slotKey, row => stored(filmId, slotKey, f(row)), at))

  def delete(filmId: FilmId, slotKey: String): Unit =
    mutate(filmId)(_.flatMap(current => nonEmpty(FilmRows(current.rows - slotKey, current.stamps - slotKey))))

  def deleteFilm(filmId: FilmId): Unit = mutate(filmId)(_ => None)

  /** Every row's composite `_id` with the instant it last changed — what both fakes answer
   *  [[SlotKeyedRows.rowIdsChecked]] and [[SlotKeyedRows.rowWrittenAtChecked]] from. */
  def writtenAt(): Map[SideRowId, Instant] =
    byFilm.asScala.flatMap { case (filmId, film) => film.stamps.map { case (k, at) => SlotKeyed.idOf(filmId, k) -> at } }.toMap

  /** Drop the rows with exactly these composite `_id`s; returns how many existed. */
  def deleteRows(ids: Set[SideRowId]): Long = {
    val present = ids.filter(writtenAt().contains)
    present.foreach(id => delete(SlotKeyed.filmIdOf(id), SlotKeyed.slotKeyOf(id)))
    present.size.toLong
  }

  /** Drop every row of these films; returns how many rows went. */
  def deleteFilms(filmIds: Set[FilmId]): Long = {
    val removed = filmIds.toSeq.map(id => forFilm(id).size.toLong).sum
    filmIds.foreach(deleteFilm)
    removed
  }

  /** Ring `onChange(filmId)` on every genuine change until the handle is closed. Listeners
   *  are rung synchronously, so there is no backlog and nothing for a demand window to
   *  bound — which is why the repositories' `watch` accept one only to honour their trait. */
  def watch(onChange: FilmId => Unit): AutoCloseable = {
    listeners.add(onChange)
    new AutoCloseable { override def close(): Unit = { listeners.remove(onChange); () } }
  }

  private def ringIf(filmId: FilmId, changed: Boolean): Unit =
    if changed then listeners.asScala.foreach(_(filmId))
}

/**
 * [[SlotKeyedRows]] over an [[InMemorySlotRows]] store — what both in-memory side-collection
 * fakes answer alike, whatever their row type: the deletes, the sweep's id reads and the
 * synchronous change ring.
 */
trait InMemorySlotKeyedRows[A] extends SlotKeyedRows {
  protected def rows: InMemorySlotRows[A]

  // An in-memory store cannot fail, so every write is `Written` and every read answers.
  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome = { rows.delete(filmId, slotKey); WriteOutcome.Written }

  def deleteFilm(filmId: FilmId): WriteOutcome = { rows.deleteFilm(filmId); WriteOutcome.Written }

  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]] = tools.ReadOutcome.Answered(rows.all().keySet)

  def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]] = tools.ReadOutcome.Answered(rows.writtenAt().keySet)

  def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, Instant]] = tools.ReadOutcome.Answered(rows.writtenAt())

  def deleteRows(ids: Set[SideRowId]): Long = rows.deleteRows(ids)

  def deleteFilms(filmIds: Set[FilmId]): Long = rows.deleteFilms(filmIds)

  // Rings listeners synchronously, so there is no queue and nothing for `demand` to
  // bound — it is accepted only to honour the trait's contract.
  override def watchApplied(onChange: (FilmId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    Some(rows.watch(filmId => onChange(filmId, () => ())))
}

object InMemorySlotRows {
  /** One film's rows and the instant each row last genuinely changed. */
  private[movies] final case class FilmRows[A](rows: Map[String, A], stamps: Map[String, Instant]) {
    /** These exact `next` rows, each one that differs from the held row stamped `at`, the stamps of rows gone dropped. */
    def replacedBy(next: Map[String, A], at: Instant): FilmRows[A] =
      FilmRows(next, stamps.filter { case (k, _) => next.contains(k) } ++ next.collect { case (k, row) if !rows.get(k).contains(row) => k -> at })

    def put(slotKey: String, row: A, at: Instant): FilmRows[A] = FilmRows(rows.updated(slotKey, row), stamps.updated(slotKey, at))
  }
  private[movies] object FilmRows {
    /** `before` with the row at `slotKey` replaced by `change` of it, stamped `at`, when there is such a row and the
     *  change is one; `before` itself otherwise — an absent row stays absent, an identical one stays unstamped. */
    def replacedIfPresent[A](before: Option[FilmRows[A]], slotKey: String, change: A => A, at: Instant): Option[FilmRows[A]] =
      before.flatMap(current => current.rows.get(slotKey).map(change).filterNot(current.rows.get(slotKey).contains)
        .map(next => current.put(slotKey, next, at))).orElse(before)

    def empty[A]: FilmRows[A] = FilmRows(Map.empty, Map.empty)
  }
}
