package services.tmdb

import models.{ImdbId, TmdbId, TmdbPersonId}
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import org.bson.{BsonBoolean, BsonDocument, BsonDouble, BsonInt32, BsonInt64, BsonNull, BsonString, BsonValue, RawBsonDocument}
import org.mongodb.scala.bson.BsonArray
import org.mongodb.scala.model.{BulkWriteOptions, DeleteOneModel, Filters, ReplaceOneModel, ReplaceOptions}
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import play.api.libs.json.{JsArray, JsBoolean, JsNull, JsNumber, JsObject, JsString, JsValue}
import services.identity.*
import services.identity.measures.*
import services.identity.measures.Film
import services.identity.vocabulary.{BsonFields, CandidateQuery, Hit, PopularityBucket}
import tools.concurrent.KeyedSerial

/** The kinds of document the normalized TMDB store keeps, each its own collection. */
enum TmdbKind(val collection: String, val answerFields: Option[Seq[String]]) derives CanEqual {
  /** A film: its record's two partial responses, the record parsed from them, and its hit fields. An
   *  answer reads the record or the hit, and of the partials (~650 of ~1,000 bytes on UK, the write path's,
   *  which re-parses the record when one changes) only the IMDb id and the runtime: a record filed before records carried
   *  its number, or its other translation's runtime, has none ([[StoredTmdbLookups]] takes them from here). */
  case Film   extends TmdbKind("tmdb_films", Some(Seq("record", "hit", "local.imdb_id", "english.imdb_id", "local.runtime", "english.runtime")))
  /** A person: the films they are credited as directing and as writing. */
  case Person extends TmdbKind("tmdb_people", None)
  /** A question: a title search's or person search's ranked ids, a find's films, IMDb's suggestions. */
  case Query  extends TmdbKind("tmdb_queries", None)
  /** What another film database FAMILY answered ([[FamilyAnswerStore]]): its title and person searches' films, and its
   *  records of films — kept long, since a released film's facts do not move. */
  case Family extends TmdbKind("identity_family_answers", None)
  /** What was asked and left unanswered, for every kind of question, and when it is due again ([[QuestionMemory]]):
   *  `unanswered|<the question's id>`, never an answer (docs/design/identity-questions.md). */
  case Marker extends TmdbKind("identity_question_markers", None)
}

object TmdbKind {
  /** One fresh `make` per kind: the per-kind table of a store's own state (a map of its documents, a set of what it read). */
  def perKind[V](make: => V): Map[TmdbKind, V] = TmdbKind.values.map(_ -> make).toMap

  /** `docs` of `kind` filed into its map of a [[perKind]] table, each as `held` keeps it: a later one for an id replaces an earlier. */
  def fileInto[V](table: Map[TmdbKind, ConcurrentHashMap[String, V]], kind: TmdbKind, docs: Seq[(String, BsonDocument)])(held: BsonDocument => V): Unit =
    docs.foreach { case (id, d) => table(kind).put(id, held(d)); () }
}

/** Where the normalized documents live: the storage seam, and nothing else. Every rule — what a
 *  response becomes, when a document changed, what a question reads — is [[TmdbStore]]'s. */
trait TmdbDocuments {
  /** These documents, by id — any number of ids: a store batches its own reads. */
  def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument]
  /** These documents as an ANSWER reads them: only `kind`'s [[TmdbKind.answerFields]] — a dotted one as a Mongo
   *  projection gives it, the sub-document (empty when it lacks the field) holding only that field. A store that
   *  can leave the rest on the server does. */
  def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] =
    if kind.answerFields.isEmpty then get(kind, ids) else get(kind, ids).view.mapValues(TmdbDocuments.project(kind, _)).toMap
  /** Each film's hit as an answer reads it ([[TmdbStore.filmHit]]: its record's, else its search hit's); a film the
   *  store holds no hit of is left out. A store that keeps answers keeps these apart from the films' records: a
   *  resolve asks every film its questions name for its hit, and reads none of their records. */
  def filmHits(ids: Seq[String]): Map[String, Hit] =
    answers(TmdbKind.Film, ids).flatMap { case (id, d) => TmdbStore.filmHit(TmdbId(id.toInt), d).map(id -> _) }
  /** [[answers]], for a caller that keeps what it reads decoded (the corpus its records): a store that keeps answers
   *  need not keep these too. */
  def answersReadThrough(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = answers(kind, ids)
  def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit
}

/** The storage half of the store's retention ([[TmdbStoreSweep]] holds its rules): which documents
 *  were last fetched long ago, and deleting one only while it still carries the stamp that was read —
 *  so a document re-fetched after the scan is kept. Apart from [[TmdbDocuments]]: only the sweep asks. */
trait TmdbDocumentRetention {
  /** Every document of `kind` whose [[TmdbStore.FetchedAt]] is before `cutoff` (epoch millis), with that
   *  stamp; one carrying no stamp is never named. Throws when the scan cannot be completed. */
  def fetchedBefore(kind: TmdbKind, cutoff: Long): Seq[(String, Long)]
  /** Delete each of `stamped` whose stamp is still the one given; how many were deleted. */
  def deleteIfStill(kind: TmdbKind, stamped: Seq[(String, Long)]): Int
}

object TmdbDocuments {
  /** `d` as an ANSWER reads it ([[TmdbDocuments.answers]]): only `kind`'s [[TmdbKind.answerFields]] — a dotted one as a
   *  Mongo projection gives it, the sub-document (empty when it lacks the field) holding only that field — or the whole
   *  document for a kind that names none. */
  def project(kind: TmdbKind, d: BsonDocument): BsonDocument = kind.answerFields.fold(d) { fields =>
    val kept = new BsonDocument()
    fields.foreach(_.split('.') match {
      case Array(field)        => Option(d.get(field)).foreach(kept.put(field, _))
      case Array(field, inner) => Option(d.get(field)).filter(_.isDocument).map(_.asDocument).foreach { sub =>
        val projected = Option(kept.get(field)).map(_.asDocument).getOrElse(new BsonDocument())
        Option(sub.get(inner)).foreach(projected.put(inner, _))
        kept.put(field, projected)
      }
      case _                   => ()
    })
    kept
  }

  /** How many of one read's batches are in flight at once — each holds one of the worker's pooled
   *  connections, so a take-up's reads overlap without taking the pool from everything else. */
  val InFlight = 4

  /** `fetch` each batch, at most [[InFlight]] at a time, and every result together: a read of many
   *  batches waits on its round-trips side by side, not one after another. */
  def inBatches[A](batches: Seq[Seq[String]], timeout: FiniteDuration)(fetch: Seq[String] => scala.concurrent.Future[Seq[A]]): Seq[A] =
    batches.grouped(InFlight).toSeq.flatMap { group =>
      Await.result(scala.concurrent.Future.sequence(group.map(fetch))(using implicitly, scala.concurrent.ExecutionContext.parasitic), timeout)
        .flatten
    }
}

/** The documents as [[MongoTmdbDocuments]] would hold them: each kept as its BSON bytes, and every read decoded from
 *  them afresh -- a reader's copy is its own, as a driver read's is. The bytes, not the decoded tree: a convergence
 *  replay holds every answer its corpus asks for (Germany's ~70k films and their questions), which as `BsonDocument`
 *  trees would take several times the heap its 4 GB leaves. */
final class InMemoryTmdbDocuments extends TmdbDocuments with TmdbDocumentRetention {
  private val byKind = TmdbKind.perKind(new ConcurrentHashMap[String, RawBsonDocument]())
  def fetchedBefore(kind: TmdbKind, cutoff: Long): Seq[(String, Long)] =
    byKind(kind).asScala.toSeq.flatMap { case (id, d) => TmdbStore.fetchedAt(d).filter(_ < cutoff).map(id -> _) }
  def deleteIfStill(kind: TmdbKind, stamped: Seq[(String, Long)]): Int = stamped.count { case (id, at) =>
    var deleted = false
    byKind(kind).computeIfPresent(id, (_, d) => if TmdbStore.fetchedAt(d).contains(at) then { deleted = true; null } else d)
    deleted
  }
  def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] =
    ids.flatMap(id => Option(byKind(kind).get(id)).map(id -> tools.BsonRoundTrip.read(_))).toMap
  // Written through the round-trip base's write half, so a document the driver refuses (a NUL in a field name) throws here too.
  def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit =
    TmdbKind.fileInto(byKind, kind, docs)(tools.BsonRoundTrip.bytes)
  def size(kind: TmdbKind): Int = byKind(kind).size
}

/** `tmdb_films` / `tmdb_people` / `tmdb_queries`: one document per entity, `_id` its key. */
final class MongoTmdbDocuments(db: MongoDatabase) extends TmdbDocuments with TmdbDocumentRetention {
  private val Timeout = 30.seconds
  private val Batch   = 500
  // A question's answer is a saving (asked again when lost): `tmdb_queries` is written {w:1, j:false}; films and people keep the default.
  private def coll(kind: TmdbKind): MongoCollection[BsonDocument] = {
    val collection = db.getCollection[BsonDocument](kind.collection)
    if kind == TmdbKind.Query then collection.withWriteConcern(tools.MongoWriteConcerns.Bookkeeping) else collection
  }

  def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = read(kind, ids, None)

  override def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = read(kind, ids, kind.answerFields)

  /** Each film's hit, its document read for the hit's fields alone ([[TmdbStore.HitFields]]): every film a take-up's
   *  searches name is asked for its hit, and the whole record each was read and decoded for was most of their bytes. */
  override def filmHits(ids: Seq[String]): Map[String, Hit] =
    read(TmdbKind.Film, ids, Some(TmdbStore.HitFields)).flatMap { case (id, d) => TmdbStore.filmHit(TmdbId(id.toInt), d).map(id -> _) }

  private def read(kind: TmdbKind, ids: Seq[String], fields: Option[Seq[String]]): Map[String, BsonDocument] =
    TmdbDocuments.inBatches(ids.distinct.grouped(Batch).toSeq, Timeout) { batch =>
      val found = coll(kind).find(Filters.in("_id", batch*))
      fields.fold(found)(f => found.projection(org.mongodb.scala.model.Projections.include(f*)))
        .batchSize(tools.MongoReplies.Default).toFuture().map(_.map { d =>
        val id = d.getString("_id").getValue
        d.remove("_id")
        id -> d
      })(using scala.concurrent.ExecutionContext.parasitic)
    }.toMap

  def fetchedBefore(kind: TmdbKind, cutoff: Long): Seq[(String, Long)] =
    tools.StampedRows.scanBefore(coll(kind), Filters.lt(TmdbStore.FetchedAt, cutoff), TmdbStore.FetchedAt)(
      _.getString("_id").getValue)(TmdbStore.fetchedAt)

  def deleteIfStill(kind: TmdbKind, stamped: Seq[(String, Long)]): Int = stamped.grouped(Batch).map { batch =>
    Await.result(coll(kind).bulkWrite(batch.map { case (id, at) =>
      DeleteOneModel(Filters.and(Filters.equal("_id", id), Filters.equal(TmdbStore.FetchedAt, BsonInt64(at))))
    }, BulkWriteOptions().ordered(false)).toFuture(), Timeout).getDeletedCount
  }.sum

  def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = docs.grouped(Batch).foreach { batch =>
    val _ = Await.result(coll(kind).bulkWrite(batch.map { case (id, d) =>
      ReplaceOneModel(Filters.equal("_id", id), d.clone().append("_id", BsonString(id)), ReplaceOptions().upsert(true))
    }, BulkWriteOptions().ordered(false)).toFuture(), Timeout)
  }
}

/**
 * TMDB's and IMDb's answers to the identity model's questions, normalized: a film once by its id,
 * a person once by theirs, and a question as the ids it named — native BSON holding only what the
 * resolver reads (the record fields `TmdbFilmRecord` parses, each hit's title/original/year and
 * popularity BUCKET). Written as responses arrive ([[TmdbNormalizer]], wherever the pipeline's or
 * the fill's client fetches), so no raw body is kept and nothing is parsed twice.
 *
 * A document is rewritten, and its key announced to [[onChanged]], only when its VALUE changes: a
 * re-fetch whose only news is TMDB's daily popularity or vote drift (54 of 60 sampled UK re-fetches)
 * changes nothing the model reads, and wakes nothing.
 */
final class TmdbStore(docs: TmdbDocuments, clock: java.time.Clock,
                      feed: services.identity.agreement.AnswerFeed,
                      history: IdentityHistory = IdentityHistory.Discard, build: String = "",
                      writes: KeyedSerial[String] = KeyedSerial.callerRuns) {
  import TmdbStore.*

  /** Call `listener` with a document's key ([[keyOf]]) whenever its value changes: the feed's TMDB keys ([[isKey]]). */
  def onChanged(listener: String => Unit): Unit = feed.subscribe(key => if isKey(key) then listener(key))

  // ── writes: one document's new value, and whether it moved ─────────────────────────

  private def update(kind: TmdbKind, id: String)(change: Option[BsonDocument] => BsonDocument): Unit =
    updateAll(kind, Seq(id), renew = true)((_, before) => change(before))

  // Each write reads its documents and writes them back, so two writes of ONE document must not
  // interleave (a film's two partials would lose one) — but writes of different documents need not
  // wait for each other: a take-up of an empty store files every film it names from the prefetch's
  // threads, and one store-wide lock made those round-trips serial. So a chain per document (a batch takes its documents' chains together; no lock is held while it reads and writes).

  /** `change` each of `ids`' documents; write, and announce, only those whose value moved — in one
   *  read and one write however many there are. One whose value did not move is only re-stamped
   *  (`fetchedAt`), at most once per [[TmdbStore.RenewEvery]], and announced to no one. Announced once
   *  written and released, so a listener never runs inside a document's chain. */
  private def updateAll(kind: TmdbKind, ids: Seq[String], renew: Boolean)(change: (String, Option[BsonDocument]) => BsonDocument): Unit = {
    val distinct = ids.distinct
    val moved = writes.run(distinct.map(keyOf(kind, _))) {
      val now     = clock.millis()
      val before  = docs.get(kind, distinct)                          // read
      val written = rewrites(distinct, before, renew, now)(change)    // decide
      if written.nonEmpty then docs.put(kind, written.map(w => w.id -> w.document))   // write
      historyOfMoved(kind, written, before, now)
      written.filter(_.moved).map(_.id)
    }
    moved.foreach(id => feed.publish(keyOf(kind, id)))
  }

  /** Each value of `written` that moved into the history, before and after — read already, no read of its own; the
   *  history's writer is a queue (AsyncIdentityHistory), so this never waits on it. */
  private def historyOfMoved(kind: TmdbKind, written: Seq[TmdbStore.Rewrite], before: Map[String, BsonDocument],
                             now: Long): Unit =
    if history ne IdentityHistory.Discard then history.append(movedEntries(kind, written, before, now, build))

  /** A title search's (or find's) films, in its order, each hit's fields kept on its film. */
  private[services] def question(id: String, films: Seq[Hit]): Unit = {
    hitsSeen(films)
    update(TmdbKind.Query, id)(_ => new BsonDocument("ids", ints(films.map(_.tmdbId.value))))
  }

  /** A person search's people, in the order the walk tries them. */
  private[services] def people(id: String, persons: Seq[TmdbPersonId]): Unit =
    update(TmdbKind.Query, id)(_ => new BsonDocument("ids", ints(persons.map(_.value))))

  /** IMDb's suggestions for a title, as `ImdbClient` reads them: its movies, and the directors among the people it
   *  suggests (`directors`, absent from a document filed before they were kept). */
  private[services] def suggestions(id: String, suggested: services.enrichment.ImdbClient.Suggested): Unit =
    update(TmdbKind.Query, id)(_ => new BsonDocument("suggestions", BsonArray.fromIterable(suggested.movies.map { s =>
      val d = new BsonDocument("id", BsonString(s.id.value)).append("rank", BsonInt32(s.rank))
      s.title.foreach(t => d.append("title", BsonString(t)))
      s.year.foreach(y => d.append("year", BsonInt32(y)))
      d
    })).append("directors", BsonArray.fromIterable(suggested.directors.map(BsonString(_)))))

  /** IMDb's record of a title (`ImdbClient.identityRecord`) — `None`, filed as null, when IMDb has no such title: what a
   *  fallback candidate is scored on ([[FallbackIds]]). */
  private[services] def imdbRecord(id: String, record: Option[Film]): Unit =
    update(TmdbKind.Query, id)(_ => new BsonDocument("record", IdentityAnswerBson.film(record)))

  /** Every title IMDb lists one of its titles under (`ImdbClient.titlesOf`). */
  private[services] def imdbTitles(id: String, titles: Seq[String]): Unit =
    update(TmdbKind.Query, id)(_ => new BsonDocument("titles", BsonArray.fromIterable(titles.map(BsonString(_)))))

  /** A person's directing and writing credits. */
  private[services] def person(id: TmdbPersonId, directed: Seq[Hit], wrote: Seq[Hit]): Unit = {
    hitsSeen(directed ++ wrote)
    update(TmdbKind.Person, id.value.toString)(_ => new BsonDocument("directed", ints(directed.map(_.tmdbId.value))).append("wrote", ints(wrote.map(_.tmdbId.value))))
  }

  /** One of a film's two record responses — `Partial.Local` or `Partial.English` — as the minimal
   *  document `TmdbFilmRecord` reads; the record is re-parsed once both are known. */
  private[services] def filmPartial(id: TmdbId, partial: Partial, minimal: JsValue): Unit =
    update(TmdbKind.Film, id.value.toString)(withPartial(_, partial, minimal))

  /** A search or credit naming films: it files a hit where no record is held, and never renews a film it
   *  only named — it did not fetch the film's record, and renewing each named film once it was a day old
   *  made every re-asked question ~20 film writes (DE's whole fill pace, for records that had not moved).
   *  A film named by several answers keeps the FIRST of their hits by [[hitOrder]], not the last filed: each
   *  carries the popularity TMDB had when it was fetched, and the bucket the resolver reads must not depend
   *  on which answer arrived last. */
  private def hitsSeen(hits: Seq[Hit]): Unit = {
    val byId = hits.groupBy(_.tmdbId.value.toString).view.mapValues(_.minBy(hitOrder)).toMap
    updateAll(TmdbKind.Film, hits.map(_.tmdbId.value.toString), renew = false) { (id, before) =>
      val d = before.getOrElse(new BsonDocument())
      if Option(d.get("record")).exists(_.isDocument) then d
      else {
        val held = Option(d.get("hit")).map(h => hitOf(TmdbId(id.toInt), h.asDocument))
        d.append("hit", hitDoc((held.toSeq :+ byId(id)).minBy(hitOrder)))
      }
    }
  }

  // ── reads ─────────────────────────────────────────────────────────────────────────

  def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = docs.get(kind, ids)
  /** What answers read of these documents ([[TmdbDocuments.answers]]). */
  def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = docs.answers(kind, ids)
  /** Each film's hit as an answer reads it ([[TmdbDocuments.filmHits]]). */
  def filmHits(ids: Seq[String]): Map[String, Hit] = docs.filmHits(ids)
  /** What answers read, for a caller that keeps it decoded ([[TmdbDocuments.answersReadThrough]]). */
  def answersReadThrough(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = docs.answersReadThrough(kind, ids)
  /** The release date each of `ids`' records holds (TMDB's `release_date`), for those that hold one: the
   *  day the rating schedule holds a film's ratings near ([[services.tasks.PremiereRatingWatch]]). */
  def releasedOn(ids: Seq[TmdbId]): Map[TmdbId, java.time.LocalDate] =
    docs.answers(TmdbKind.Film, ids.map(_.value.toString)).flatMap { case (id, d) =>
      Option(d.get("record")).flatMap(IdentityAnswerBson.filmOf).flatMap(_.released).map(TmdbId(id.toInt) -> _)
    }
  /** The film TMDB's find of `imdbId` named first — `Some(None)` when it named none, `None` while no find is held. */
  def foundFirst(imdbId: ImdbId): Option[Option[TmdbId]] = {
    val id = findId(imdbId)
    docs.get(TmdbKind.Query, Seq(id)).get(id).map(d => BsonFields.intsOf(d.get("ids")).headOption.map(TmdbId(_)))
  }
}

object TmdbStore {
  /** When a document's value last moved (epoch millis): the watermark a restart replays after. */
  val ChangedAt = "changedAt"
  /** When TMDB last gave the document, changed or not (epoch millis, re-stamped at most once per
   *  [[RenewEvery]]): how old an answer is when the fill picks what to ask again. */
  val FetchedAt = "fetchedAt"
  /** How often an unchanged answer is re-stamped at most — each re-stamp is a write. */
  val RenewEvery: FiniteDuration = 1.day
  private val Stamps = Seq(ChangedAt, FetchedAt)
  /** `d` without its stamps: its value, as a write compares it. */
  def unstamped(d: BsonDocument): BsonDocument = { val c = d.clone(); Stamps.foreach(c.remove); c }
  def fetchedAt(d: BsonDocument): Option[Long] = BsonFields.int64(d.get(FetchedAt))
  /** Was `d` given longer than `age` ago — or never stamped: an answer to ask again. */
  def olderThan(d: BsonDocument, age: FiniteDuration, clock: java.time.Clock): Boolean = fetchedAt(d).forall(clock.millis() - _ > age.toMillis)

  /** What [[filmHit]] reads of a film's document: its record's hit fields ([[IdentityAnswerBson.hitOf]]), else a search's hit. */
  val HitFields: Seq[String] = Seq("record.title", "record.originalTitle", "record.year", "record.popularity", "hit")

  /** A film's hit as the questions naming it read it: from its record once known, else the hit
   *  fields a search or credit gave. `None` when neither is held (the film was never named). */
  def filmHit(id: TmdbId, film: BsonDocument): Option[Hit] =
    Option(film.get("record")).filter(_.isDocument).map(record => IdentityAnswerBson.hitOf(id, record.asDocument, PopularityBucket.rounded(0.0)))
      .orElse(Option(film.get("hit")).map(h => hitOf(id, h.asDocument)))

  /** One document [[TmdbStore]] writes: its id, the document, and whether its VALUE moved (false: only re-stamped). */
  private[tmdb] final case class Rewrite(id: String, document: BsonDocument, moved: Boolean)

  /** What [[TmdbStore]] writes of each of `ids` (`before`: the documents it held), `now`: the `change`d document, stamped
   *  changed, when its value moved, else only re-stamped when `renew` and due, else nothing. */
  private[tmdb] def rewrites(ids: Seq[String], before: Map[String, BsonDocument], renew: Boolean, now: Long)(
      change: (String, Option[BsonDocument]) => BsonDocument): Seq[Rewrite] =
    ids.flatMap { id =>
      val was   = before.get(id)
      val value = was.map(unstamped)
      val after = change(id, value.map(_.clone()))   // `change` may edit what it is given: compare with an untouched copy
      if !value.contains(after) then Some(Rewrite(id, after.append(ChangedAt, BsonInt64(now)).append(FetchedAt, BsonInt64(now)), moved = true))
      else was.filter(d => renew && fetchedAt(d).forall(_ < now - RenewEvery.toMillis))
        .map(d => Rewrite(id, d.clone().append(FetchedAt, BsonInt64(now)), moved = false))
    }

  /** The history entries of the values of `written` that moved: before (from `before`) and after. */
  private[tmdb] def movedEntries(kind: TmdbKind, written: Seq[Rewrite], before: Map[String, BsonDocument], now: Long,
                           build: String): Seq[HistoryEntry] =
    written.collect { case Rewrite(id, d, true) =>
      HistoryEntry(HistoryEntry.answer(kind), id, now, before.get(id).map(HistoryTmdbDocuments.valueOf(kind, _)),
        Some(HistoryTmdbDocuments.valueOf(kind, d)), build)
    }

  /** A film's document (`before`, when held) with one of its two record responses set; the record is re-parsed once both
   *  are known. */
  private[tmdb] def withPartial(before: Option[BsonDocument], partial: Partial, minimal: JsValue): BsonDocument = {
    val d = before.getOrElse(new BsonDocument())
    d.put(partial.field, bsonOf(minimal))
    (Option(d.get(Partial.Local.field)), Option(d.get(Partial.English.field))) match {
      case (Some(local), Some(english)) =>
        val record = TmdbFilmRecord.parse(Seq(jsonOf(local), jsonOf(english))).map(_._1)
        d.put("record", IdentityAnswerBson.film(record))
        // A film with a record is read from it alone; a hit's fields only stand in until then.
        if record.isDefined then { val _ = d.remove("hit") }
      case _ => d.remove("record")
    }
    d
  }

  /** The key a document is announced and tracked under (`ObservationReads`). */
  def keyOf(kind: TmdbKind, id: String): String = s"${kind.collection}:$id"
  private val Prefixes = Seq(TmdbKind.Film, TmdbKind.Person, TmdbKind.Query).map(kind => s"${kind.collection}:")
  /** Is `key` one this store announces ([[keyOf]] of a film, a person or a question) — of all the feed carries? */
  def isKey(key: String): Boolean = Prefixes.exists(key.startsWith)

  /** Which of a film's two record responses: the deployment language's `…?append_to_response=
   *  credits,release_dates`, or en-US `…?append_to_response=alternative_titles`. */
  enum Partial(val field: String) {
    case Local   extends Partial("local")
    case English extends Partial("english")
  }

  /** The document a candidate question is answered from first: its search, person search or IMDb
   *  suggestions — the one whose age says when it was last asked. */
  def questionId(language: String, query: CandidateQuery): String = query match {
    case CandidateQuery.Title(text)    => titleSearchId(language, text)
    case CandidateQuery.Director(name) => personSearchId(CandidateQuery.personName(name))
    case CandidateQuery.Imdb(title)    => imdbSuggestionsId(title)
    case CandidateQuery.ImdbTitled(t)  => imdbSuggestionsId(t)
    case CandidateQuery.TitleCredit(t) => imdbSuggestionsId(t)
  }

  // Question ids, by the parameters that decide their answer.
  def titleSearchId(language: String, query: String): String = s"movie|$language|$query"
  def personSearchId(query: String): String                  = s"person|$query"
  /** Is question id `id` a person search's ([[personSearchId]]), whose ids are people? */
  def isPersonSearch(id: String): Boolean                    = id.startsWith("person|")
  def findId(imdbId: ImdbId): String                         = s"find|$imdbId"
  def imdbTitlesId(imdbId: ImdbId): String                   = s"imdbtitles|$imdbId"
  def imdbRecordId(imdbId: ImdbId): String                   = s"imdbrecord|$imdbId"
  def suggestionsId(url: String): String                     = s"imdb|${url.stripPrefix(services.enrichment.ImdbClient.SuggestionBase)}"
  /** The suggestions document IMDb's suggestions for `title` are filed under. */
  def imdbSuggestionsId(title: String): String               = suggestionsId(services.enrichment.ImdbClient.suggestionUrl(title))

  private def ints(values: Seq[Int]): BsonArray = BsonArray.fromIterable(values.map(BsonInt32(_)))

  /** A hit's fields as the resolver reads them — popularity as its bucket. */
  def hitDoc(hit: Hit): BsonDocument = {
    val d = new BsonDocument("title", BsonString(hit.title)).append("popularity", BsonInt32(PopularityBucket.of(hit.popularity)))
    hit.originalTitle.foreach(t => d.append("originalTitle", BsonString(t)))
    hit.year.foreach(y => d.append("year", BsonInt32(y)))
    d
  }
  /** Which of a film's hits it holds: the most popular bucket, then by title, original title and year — a
   *  total order over what a hit document keeps, so the held hit is the same whatever order answers arrive in. */
  private def hitOrder(hit: Hit): (Int, String, String, Int) =
    (-PopularityBucket.of(hit.popularity), hit.title, hit.originalTitle.getOrElse(""), hit.year.getOrElse(0))
  def hitOf(id: TmdbId, d: BsonDocument): Hit =
    Hit(id, d.getString("title").getValue, Option(d.get("originalTitle")).map(_.asString.getValue),
      Option(d.get("year")).map(_.asInt32.getValue), PopularityBucket.representative(d.getInt32("popularity").getValue))

  /** Plain JSON as BSON and back: the minimal record partials, whose shape is TMDB's. */
  def bsonOf(js: JsValue): BsonValue = js match {
    case JsObject(fields) => val d = new BsonDocument(); fields.foreach { case (k, v) => d.append(k, bsonOf(v)) }; d
    case JsArray(values)  => BsonArray.fromIterable(values.map(bsonOf))
    case JsString(s)      => BsonString(s)
    case JsNumber(n)      => if n.isValidInt then BsonInt32(n.toInt) else if n.isValidLong then BsonInt64(n.toLong) else BsonDouble(n.toDouble)
    case b: JsBoolean     => BsonBoolean(b.value)
    case JsNull           => BsonNull()
  }
  def jsonOf(value: BsonValue): JsValue =
    if value.isDocument then JsObject(value.asDocument.entrySet.asScala.toSeq.map(e => e.getKey -> jsonOf(e.getValue)))
    else if value.isArray then JsArray(value.asArray.getValues.asScala.toSeq.map(jsonOf))
    else if value.isString then JsString(value.asString.getValue)
    else if value.isInt32 then JsNumber(value.asInt32.getValue)
    else if value.isInt64 then JsNumber(value.asInt64.getValue)
    else if value.isDouble then JsNumber(BigDecimal(value.asDouble.getValue))
    else if value.isBoolean then JsBoolean(value.asBoolean.getValue)
    else JsNull
}
