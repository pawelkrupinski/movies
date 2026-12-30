package services.readmodel

import models.{CardId, CityScreening, CitySlug, ResolvedMovie, ScreeningId}

/**
 * A live change-stream subscription. `live` reports whether the stream is still
 * delivering: it flips to `false` once the stream has terminally ended (the
 * driver gave up resuming). A consumer watching `live` knows when its in-memory
 * view may have drifted and a full reload is owed.
 */
trait StreamSubscription extends AutoCloseable {
  def live: Boolean
}

/**
 * A position in the read model's change history, taken with
 * [[ReadModelReader.streamCheckpoint]] and handed back to `watchMovies` /
 * `watchScreenings` to replay every change made since. Opaque: its value means
 * something only to the store that issued it (Mongo's cluster time).
 */
final case class StreamCheckpoint(value: Long)

/**
 * A screening's identity without its payload — `_id` to delete it, `filmId` to
 * test against the live source. The reconcile prune reads only these two fields,
 * so [[ReadModelReader.findAllScreeningRefs]] projects them server-side instead of
 * decoding the whole `web_screenings` corpus (6k+ documents) onto the heap.
 */
final case class ScreeningRef(_id: ScreeningId, filmId: CardId) {
  /** The city the row is filed under, read back off its `_id` — `<card>|<city>|<cinema>`, the card
   *  being the film id or `<film>~<variant>` (`ReadModelProjection.screeningId`). A film id may
   *  itself hold a `|` (a legacy `title|year` id), so the city is found AFTER the film id, never by
   *  splitting the whole id. None for an id not shaped so. */
  def citySlug: Option[CitySlug] = parts.map((_, city, _) => CitySlug(city))

  /** The card and the venue the row is for, without the city it is filed under: two rows with the
   *  same key are one venue's showings of one card, filed under two cities. */
  def venueKey: Option[(String, String)] = parts.map((card, _, venue) => (card, venue))

  /** (card, city, venue) off `<card>|<city>|<venue>`. */
  private def parts: Option[(String, String, String)] =
    Option.when(_id.value.startsWith(filmId.value))(_id.value.substring(filmId.value.length)).flatMap { rest =>
      val afterCard = rest.indexOf('|')
      val end       = if afterCard < 0 then -1 else rest.indexOf('|', afterCard + 1)
      Option.when(end > afterCard + 1)(
        (filmId.value + rest.substring(0, afterCard), rest.substring(afterCard + 1, end), rest.substring(end + 1)))
    }
}

/** What the share-card janitor needs of one `web_movies` document: the card it points at — so it
 *  can tell which films' files are still referenced without decoding the whole film. */
final case class ShareCardRef(filmId: CardId, shareCard: Option[String])

/** One card as the read model holds it: its `web_movies` document (None when there is none) and
 *  every `web_screenings` row filed under its id. */
final case class StoredCard(movie: Option[ResolvedMovie], screenings: Seq[CityScreening])

/** A `web_screenings` row as the WEB holds it: without the fields only the worker reads.
 *  `listingKeys` (the identity cutover's per-row listing keys) is 6–13% of the collection's
 *  bytes — 11 MB of US's 187 MB on 2026-10-04 — and nothing the web renders or compares reads it,
 *  so its boot hydrate and change stream leave it on the server rather than pay for it on the
 *  wire and the heap. The worker's reads keep every field: its projector compares rows whole. */
object ServedScreening {
  /** What a served read projects away — field names as stored. */
  val WorkerOnlyFields: Seq[String] = Seq("listingKeys")
  /** The row as a served read returns it: a store that cannot project gets the same answer. */
  def apply(row: CityScreening): CityScreening = row.copy(listingKeys = Seq.empty)
}

/**
 * Read side of the denormalised read model — what the **web** depends on.
 * Segregated from [[ReadModelWriter]] (ISP): the serving app never writes, so
 * it compiles against reads + change-stream watches only.
 *
 * `watchMovies` / `watchScreenings` deliver each insert / update / replace as
 * an `onUpsert` and each delete as an `onDelete(id)` — so a consumer cache can
 * apply both incrementally instead of reloading. Best-effort: a store that
 * can't stream (disabled, or a standalone Mongo) returns `None` and the caller
 * falls back to a periodic full reload.
 *
 * A watch opened with `from = None` starts NOW; with a [[StreamCheckpoint]] from
 * [[streamCheckpoint]] it first replays every change made since that point. A
 * consumer that hydrates with a full read and then watches must take the
 * checkpoint BEFORE the read: a write landing between the read and the watch is
 * otherwise in neither.
 *
 * `countMovies` / `countScreenings` are the cheap integrity probe: a server-side
 * document count (no payload decode) the consumer's backstop compares against
 * its in-memory size to detect drift without re-reading the whole corpus. A
 * negative result means the count is unavailable (disabled / failed) — treat it
 * as "unknown" and reload.
 */
trait ReadModelReader {
  def enabled: Boolean
  def findAllMovies(): Seq[ResolvedMovie]

  /** Every film, as the read it is: failed when the scan could not read them all — "no films" is a
   *  different fact from "could not read the films". The in-memory store cannot fail. */
  def findAllMoviesChecked(): tools.ReadOutcome[Seq[ResolvedMovie]] = tools.ReadOutcome.Answered(findAllMovies())
  def findAllScreenings(): Seq[CityScreening]

  /** Every read-model screening, handed to `f` a page at a time instead of buffered whole,
   *  plus whether the read was complete. For a caller that keeps a little of each row: the
   *  projector's boot seed held all of US `web_screenings` at once (~400 MB, every showtime)
   *  to keep an id and a hash per row, overlapping the identity take-up into full-GC storms.
   *  The in-memory store has nothing to page, so the default walks [[findAllScreenings]]. */
  def foreachScreening(f: CityScreening => Unit): tools.ScanOutcome = { findAllScreenings().foreach(f); tools.ScanOutcome.complete }

  /** [[foreachScreening]] as the web serves each row ([[ServedScreening]]) — the web read model's
   *  hydrate. The Mongo store leaves the worker-only fields on the server; the default strips them. */
  def foreachServedScreening(f: CityScreening => Unit): tools.ScanOutcome = foreachScreening(row => f(ServedScreening(row)))

  /** Just the `_id`s of every read-model movie — the read-model sweeper's reconcile prune
   *  needs only the id set to spot orphaned films, never the full `ResolvedMovie`
   *  payload. Default derives from [[findAllMovies]] (fine for the in-memory
   *  store); the Mongo store projects `{_id}` so the worker's 30-min reconcile
   *  never decodes the whole `web_movies` collection just to diff ids. */
  def findAllMovieIdsChecked(): tools.ReadOutcome[Seq[CardId]] = tools.ReadOutcome.Answered(findAllMovies().map(_._id))

  /** The (`_id`, `filmId`) of every read-model screening — the prune deletes a
   *  screening whose `filmId` is no longer live and reads no other field. Default
   *  derives from [[findAllScreenings]]; the Mongo store projects `{_id, filmId}`
   *  so 6k+ screening documents collapse to a few id strings instead of full
   *  `CityScreening` payloads on the heap. */
  def findAllScreeningRefsChecked(): tools.ReadOutcome[Seq[ScreeningRef]] =
    tools.ReadOutcome.Answered(findAllScreenings().map(s => ScreeningRef(s._id, s.filmId)))

  /** Every document's [[ShareCardRef]], failed like [[findAllMovieIdsChecked]] when the read could
   *  not be completed: an incomplete read must prune nothing, since a card missing from the answer
   *  would read as unreferenced. The default decodes whole documents; the Mongo reader projects
   *  the two fields server-side. */
  def findAllShareCardRefsChecked(): tools.ReadOutcome[Seq[ShareCardRef]] =
    tools.ReadOutcome.Answered(findAllMovies().map(m => ShareCardRef(m._id, m.shareCard)))

  /** One card's stored documents — what the worker's content audit compares with a fresh
   *  projection — or a FAILED outcome (with its cause) when the read failed, which is not the fact
   *  "no such card" (that is an answer: a card with no movie and no rows). The default
   *  derives from the whole-collection reads (fine for the in-memory store); the Mongo reader
   *  makes two reads by `_id`. */
  def findCard(id: CardId): tools.ReadOutcome[StoredCard] =
    tools.ReadOutcome.Answered(StoredCard(findAllMovies().find(_._id == id), findAllScreenings().filter(_.filmId == id)))

  /** The server-side document counts — the backstop's drift check — failed when the count could
   *  not be taken, which is no evidence about the model either way. */
  def countMovies(): tools.ReadOutcome[Long]
  def countScreenings(): tools.ReadOutcome[Long]
  /** Where the change history stands now — absent when the store cannot replay from a point
   *  (disabled, a standalone Mongo), in which case a watch can only start now; FAILED when the
   *  store could not be asked, which is not "start now": a watch's cursor opens asynchronously, so
   *  "now" is whenever the store answers again — past any write made before then. */
  def streamCheckpoint(): tools.ReadOutcome[StreamCheckpoint]
  def watchMovies(onUpsert: ResolvedMovie => Unit, onDelete: CardId => Unit, from: Option[StreamCheckpoint]): Option[StreamSubscription]
  /** Delivers each row as the web serves it ([[ServedScreening]]): its only consumer is the web's model. */
  def watchScreenings(onUpsert: CityScreening => Unit, onDelete: ScreeningId => Unit, from: Option[StreamCheckpoint]): Option[StreamSubscription]
  def close(): Unit
}

/**
 * Write side of the denormalised read model — what the **worker's projector**
 * depends on. Each write is keyed by the document's own `_id`, and a write that
 * FAILED THROWS: the projector remembers each card and venue it wrote and skips an
 * identical projection next time, so a failure swallowed here left it remembering a
 * document the store never took — skipped by every later projection, written only by
 * the sweep's heal or content slice. Thrown, the projector forgets it and the row's
 * next change retries it. (`MovieRepository` answers a `WriteOutcome` instead; the
 * projector's only need is "did it land", which a throw already carries.)
 */
trait ReadModelWriter {
  def enabled: Boolean
  def upsertMovie(m: ResolvedMovie): Unit
  def deleteMovie(id: CardId): Unit
  def upsertScreening(s: CityScreening): Unit
  /** Each of `screenings` upserted — in one write where the store can make it one: a card's
   *  screenings are written together (a wide US release has one per city), and a round trip
   *  apiece was most of a country's first projection. Throws as [[upsertScreening]] does. */
  def upsertScreenings(screenings: Seq[CityScreening]): Unit = screenings.foreach(upsertScreening)
  def deleteScreening(id: ScreeningId): Unit
  /** Each of `ids` deleted — in one write where the store can make it one, as [[upsertScreenings]]: a card's rows gone in
   *  one diff, or every row of a card removed. Throws as [[deleteScreening]] does. */
  def deleteScreenings(ids: Seq[ScreeningId]): Unit = ids.foreach(deleteScreening)
  def close(): Unit
}
