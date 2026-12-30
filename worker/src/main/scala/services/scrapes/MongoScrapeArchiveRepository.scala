package services.scrapes

import java.time.Instant

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

import com.mongodb.WriteConcern
import com.mongodb.client.model.UpdateOptions
import models.{ArchivedScrape, BarrenAttempt, Cinema, CinemaMovie, ContentStamp, LeanListing, SuccessfulScrape}
import org.bson.codecs.EncoderContext
import org.bson.conversions.Bson
import org.bson.{BsonDocument, BsonDocumentWriter, BsonString}
import tools.MongoGuard
import tools.{Versioned, VersionedWrite}
import org.mongodb.scala.model.{Filters, Projections, Updates}
import org.mongodb.scala.{FindObservable, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}

/**
 * Mongo-backed `ScrapeArchiveRepository`, collection `cinema_scrapes` — one row
 * per cinema, its listing replaced on every scrape that has content.
 *
 * A successful scrape overwrites its row's listing outright. A barren attempt reads the row's
 * `scrapedAt` and `lastBarren` first — the "only if newer" rule and the run it continues — and
 * writes the marker only while the row still holds them (`tools.GuardedWrite`), so a listing
 * that lands in between is never marked barren behind it.
 *
 * Relaxed write concern, and every operation `Try`-guarded: this collection is a
 * side-record of a scrape that has already happened, so a failed write must
 * never break the scrape that produced it. The next scrape rewrites the row.
 */
open class MongoScrapeArchiveRepository(
  sharedDb:   Option[MongoDatabase],
  // `cinema_scrapes`, unless the same rules keep another venue-keyed listing set (the identity
  // projection's accepted listings, `IdentityListingIntake.Collection`).
  collection: String = ScrapeArchiveRepository.Collection,
  // Called once per lean page whose stage relays' days could not be read (`screeningDays`).
  daysUnread: () => Unit = () => (),
  // The first wait between a failed scan page's attempts, doubling; a spec that makes a page fail on purpose shortens it.
  scanBackoff: scala.concurrent.duration.FiniteDuration = MongoScrapeArchiveRepository.ScanBackoff
) extends VersionedScrapeArchive with BestEffortVenueStore {
  private val WriteTimeout = 30.seconds
  private val GuardedWriteTimeout = 30.seconds
  private val ReadTimeout30s = 30.seconds
  private val PageReadTimeout = 60.seconds
  private val ReadTimeout60s = 60.seconds
  protected val storeName = "ScrapeArchiveRepository"

  private lazy val coll: Option[MongoCollection[StoredScrapeDto]] = sharedDb.map { db =>
    val c = db.withCodecRegistry(ScrapeArchiveCodecs.registry)
      .getCollection[StoredScrapeDto](collection)
      .withWriteConcern(WriteConcern.W1.withJournal(false))
    // No secondary index: every read and write here addresses a venue by `_id` or pages by it.
    // The `scrapedAt` and `lastBarren.at` indexes this used to build were for "which venues went
    // stale / are failing" reads that were never written — paid on every scrape's write for nothing.
    c
  }

  def enabled: Boolean = coll.isDefined

  /** `$set`s the listing's fields and `$unset`s the ones it leaves empty (the barren marker
   *  among them), rather than replacing the row: the row also carries fields this repository
   *  does not own (the scrape guards' state, `MongoScrapeGuardLedger`), which a replace on
   *  every scrape would wipe. An empty field encodes as nothing at all, so without the unset
   *  the previous scrape's value would outlive it. Every write takes the row's version one on. */
  protected def storeSuccess(cinema: Cinema, city: Option[String], scrape: SuccessfulScrape): Unit =
    coll.foreach { c =>
      val (id, update) = successUpdate(cinema, city, scrape)
      bestEffort(cinema, "record") {
        Await.result(c.updateOne(Filters.eq("_id", id), update, new UpdateOptions().upsert(true)).toFuture(), WriteTimeout)
      }
    }

  /** [[storeSuccess]]'s update, only while the row is still at the version `expected` — what [[readVersioned]] read. */
  def replaceListingIf(expected: Long, cinema: Cinema, city: Option[String], scrape: SuccessfulScrape): VersionedWrite =
    coll.fold(VersionedWrite.Landed) { c =>
      val (id, update) = successUpdate(cinema, city, scrape)
      versionedWrite(cinema, "replaceListing")(
        MongoGuard.updateIfUnchanged(c, MongoGuard.atVersion(new BsonString(id), MongoScrapeArchiveRepository.VersionField, expected),
          update, GuardedWriteTimeout, absent = MongoGuard.AbsentRow.Create))
    }

  private def successUpdate(cinema: Cinema, city: Option[String], scrape: SuccessfulScrape): (String, Bson) = {
    val dto     = StoredScrapeDto.fromSuccess(cinema, city, scrape)
    val encoded = new BsonDocument()
    ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto])
      .encode(new BsonDocumentWriter(encoded), dto, EncoderContext.builder().build())
    val fields  = encoded.entrySet().asScala.toSeq.filterNot(_.getKey == "_id")
      .map(e => Updates.set(e.getKey, e.getValue))
    val emptied = dto.productElementNames.filterNot(encoded.containsKey).map(Updates.unset).toSeq
    (dto._id, Updates.combine((fields ++ emptied :+ MongoGuard.bumped(MongoScrapeArchiveRepository.VersionField))*))
  }

  protected def storeBarren(cinema: Cinema, city: Option[String], attempt: BarrenAttempt): Unit =
    coll.foreach { c =>
      // Decided on the row as read — the "only if newer" rule and the run the marker continues — and
      // written only while the row still holds what was read (`MongoGuard`): a listing, or another
      // blank scrape's marker, landing in between sends it round again, decided afresh. The upsert
      // branch (first-ever sighting of a cinema that has only failed) creates a content-less row,
      // which decodes as `lastSuccess = None`.
      bestEffort(cinema, "recordBarren") {
        val written = tools.GuardedWrite(MongoScrapeArchiveRepository.BarrenWriteAttempts)(() => barrenGuardRead(cinema)) { asRead =>
          val existing = asRead.map(decodeStored)
          Option.when(!existing.flatMap(_.scrapedAt).exists(_.isAfter(attempt.at))) {
            // The decision itself is the shared pure one, never this store's own idea of when a run began.
            val run    = BarrenAttempt.continuing(existing.flatMap(_.lastBarren).flatMap(_.toDomain), attempt)
            val marker = Updates.set("lastBarren", BarrenAttemptDto.from(run))
            val bumped = Updates.combine(marker, MongoGuard.bumped(MongoScrapeArchiveRepository.VersionField))
            city.fold(bumped)(name => Updates.combine(bumped, Updates.setOnInsert("city", name)))
          }
        } { (asRead, update) =>
          MongoGuard.updateIfUnchanged(c,
            MongoGuard.unchanged(new BsonString(cinema.displayName), asRead, MongoScrapeArchiveRepository.BarrenGuardFields),
            update, GuardedWriteTimeout, absent = MongoGuard.AbsentRow.Create)
        }
        written match {
          case tools.GuardedWrite.ChangedUnderYou(attempts) =>
            logger.warn(s"ScrapeArchiveRepository.recordBarren(${cinema.displayName}): the row changed between its read and " +
              s"its write $attempts times in a row — the marker is not written; the next blank scrape writes it")
          case _ => ()
        }
      }
    }

  /** The fields a blank scrape's marker is decided on, as stored — the guard compares them raw. A
   *  seam a spec uses to land a write between this read and the marker's. */
  protected def barrenGuardRead(cinema: Cinema): Option[BsonDocument] = coll.flatMap { c =>
    Await.result(c.withDocumentClass[BsonDocument]().find(Filters.eq("_id", cinema.displayName))
      .projection(Projections.include(MongoScrapeArchiveRepository.BarrenGuardFields*)).headOption(), ReadTimeout30s)
  }

  private def decodeStored(document: BsonDocument): StoredScrapeDto =
    ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto])
      .decode(new org.bson.BsonDocumentReader(document), org.bson.codecs.DecoderContext.builder().build())

  def find(cinema: Cinema): Option[ArchivedScrape] = read(cinema).toOption.flatten

  /** Read raw and decoded apart: a row the codec refuses is NOT a failed read. Answered as one, the
   *  identity intake would leave every scrape of its venue undecided for good; read as absent, the
   *  next scrape's write replaces it. */
  override def read(cinema: Cinema): Try[Option[ArchivedScrape]] = readVersioned(cinema).map(_.value)

  def readVersioned(cinema: Cinema): Try[Versioned[Option[ArchivedScrape]]] =
    coll.fold[Try[Versioned[Option[ArchivedScrape]]]](Success(Versioned(None, 0L))) { c =>
      val row = Try(Await.result(c.withDocumentClass[BsonDocument]().find(Filters.eq("_id", cinema.displayName)).headOption(), ReadTimeout30s))
      row.failed.foreach(e => logger.warn(s"ScrapeArchiveRepository.find(${cinema.displayName}) failed: ${e.getMessage}"))
      row.map(document => Versioned(document.flatMap(decodedRow(cinema, _)),
        MongoGuard.versionOf(document.flatMap(d => Option(d.get(MongoScrapeArchiveRepository.VersionField))))))
    }

  private[scrapes] def decodedRow(cinema: Cinema, document: BsonDocument): Option[ArchivedScrape] =
    Try(ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto])
      .decode(new org.bson.BsonDocumentReader(document), org.bson.codecs.DecoderContext.builder().build())) match {
      case Success(dto) => StoredScrapeDto.toDomain(dto)
      case Failure(exception) =>
        logger.error(s"ScrapeArchiveRepository.find(${cinema.displayName}): undecodable row " +
          s"(${exception.getClass.getSimpleName}: ${exception.getMessage}) — read as absent, for the next scrape to replace")
        None
    }

  /** Paged exactly like `scan` and for the same reason — the row COUNT, not
   *  the row size, is what recurses the driver's completion chain into a
   *  StackOverflowError — but projected down to `_id`, `scrapedAt` and
   *  `lastBarren.noScheduleListed` so a reading that only wants timestamps doesn't
   *  drag every archived film across with it.
   *
   *  An incomplete scan yields an EMPTY map, never the rows it managed to get.
   *  The caller counts cinemas that have produced nothing; a short read would
   *  hand it a list of cinemas that merely weren't fetched, and it would publish
   *  that as an outage. */
  def contentStamps(): Map[String, ContentStamp] = coll.toSeq.flatMap { c =>
    val stamps    = c.withDocumentClass[ContentStampDto]()
    val collected = Seq.newBuilder[ContentStampDto]
    val complete  = tools.KeysetScan.scan[ContentStampDto](
      label          = "ScrapeArchiveRepository content-stamp batch",
      paging = tools.MongoReplies.Paging(MongoScrapeArchiveRepository.FindAllBatchSize, ScanAttempts, scanBackoff.toMillis),
      keyOf          = _._id,
      fetchPage      = (afterId, limit) => {
        val filter = afterId.fold(Filters.empty())(Filters.gt("_id", _))
        Await.result(
          stamps.find(filter)
            .projection(Projections.include("scrapedAt", "lastBarren.noScheduleListed"))
            .sort(org.mongodb.scala.model.Sorts.ascending("_id"))
            .limit(limit).batchSize(tools.MongoReplies.ScrapeArchive).toFuture(),
          PageReadTimeout)
      },
      onIncomplete   = exception =>
        logger.error(s"ScrapeArchiveRepository.contentStamps incomplete after retries: " +
          s"${exception.getClass.getSimpleName}: ${exception.getMessage}")
    )(batch => collected ++= batch)

    if complete.isComplete then collected.result().map(d => d._id -> d.toDomain)
    else {
      logger.error(s"ScrapeArchiveRepository.contentStamps discarding ${collected.result().size} row(s) from an " +
        "incomplete scan — returning empty so unfetched cinemas are never counted as barren")
      Seq.empty
    }
  }.toMap

  /**
   * Every archived scrape, read in keyset-paged batches rather than through one
   * unbounded `find()`, each page decoded and handed over before the next is fetched.
   *
   * The unbounded form did not merely run slowly on a large archive — it CRASHED.
   * A single cursor over a big collection recurses the async driver's per-message
   * completion chain deep enough to throw `StackOverflowError` on a driver I/O
   * thread (see [[tools.KeysetScan]], which exists because `movies` and
   * `screenings` hit exactly this). The crash lands on an uncaught I/O thread, not
   * on the caller's `Await`, so nothing here catches it: the future simply never
   * completes and the caller sees a 120s timeout with no cause attached. That is
   * precisely what the country-convergence legs saw against Germany's 1,515-row
   * archive — nine consecutive timeouts and two `StackOverflowError`s in threads
   * nobody was watching — and it will reach any caller as a country's archive grows.
   *
   * Paging caps how many rows one cursor delivers, keeping the completion chain
   * shallow. Each batch is an independently retried, idempotent `_id > afterId`
   * query, so a partial failure costs a page rather than the whole read.
   *
   * Still best-effort, like every read here: an incomplete scan logs and answers
   * incomplete, which `findAll` turns into an empty archive.
   */
  def scan(consume: Seq[ArchivedScrape] => Unit): tools.ScanOutcome = scanVenues(_ => true)(consume)

  /** [[scan]], fetching only the rows whose `_id` names a venue `keep` admits: the ids are read
   *  first anyway, so a venue left out costs its id and nothing else. */
  override def scanVenues(keep: Cinema => Boolean)(consume: Seq[ArchivedScrape] => Unit): tools.ScanOutcome =
    scanRows(keep, lean = false)(page => consume(page.flatMap(StoredScrapeDto.toDomain)))

  /** [[scanVenues]] with `films.showtimes` left on the server and in the reader: each film's showtimes digest is read
   *  instead, as it was written — and of a film billing a stage work, the days it screens on ([[LeanListing.leanFilm]]),
   *  asked of the server for those films alone ([[screeningDays]]); of every other film, the first day, which dates the
   *  season it screens in ([[firstDays]], [[LeanListing.seasonOnly]]). A venue holding a film written before the digest
   *  existed is read again whole once the lean scan is done — a row's next scrape writes it with one. */
  override def scanLean(keep: Cinema => Boolean, keepsDays: CinemaMovie => Boolean)(consume: Seq[LeanListing] => Unit): tools.ScanOutcome = {
    val undigested = Set.newBuilder[String]
    val stageTitles = new LeanListing.ByTitle(keepsDays)
    val lean = scanRows(keep, lean = true) { page =>
      val (digested, older) = page.partition(_.films.getOrElse(Nil).forall(_.showtimesDigest.isDefined))
      undigested ++= older.map(_._id)
      consume(dated(leanRows(digested), stageTitles))
    }
    val whole = undigested.result()
    if whole.isEmpty then lean else lean.andThen(scanVenues(c => whole(c.displayName))(page => consume(page.flatMap(LeanListing.of(_, keepsDays)))))
  }

  /** The digested rows of a scanned page as lean listings: each film with its showtimes' digest. */
  private def leanRows(digested: Seq[StoredScrapeDto]): Seq[LeanListing] =
    digested.flatMap(dto => StoredScrapeDto.toDomain(dto).flatMap(row => row.lastSuccess.map(s =>
      LeanListing(row.cinema, s.at, s.films.zip(dto.films.getOrElse(Nil)).flatMap { case (film, stored) => stored.showtimesDigest.map(film -> _) }))))

  /** `rows` with the days each film keeps: a stage work's ([[stageTitles]]) the days it screens on, every other
   *  film's its first day — read of the very showtimes the digest was read with: a row re-scraped between the two
   *  reads keeps none. */
  private def dated(rows: Seq[LeanListing], stageTitles: LeanListing.ByTitle): Seq[LeanListing] = {
    val staged = rows.flatMap(row => row.films.iterator.zipWithIndex.collect {
      case ((film, _), index) if stageTitles(film) => (row.cinema.displayName, index, film.movie.rawTitle.getOrElse(film.movie.title)) })
    val days   = stageDays(staged)
    val wanted = staged.iterator.map { case (venue, index, _) => venue -> index }.toSet
    val firsts = seasonFirstDays(rows)
    rows.map(row => row.copy(films = row.films.zipWithIndex.map { case ((film, digest), index) =>
      val key = row.cinema.displayName -> index
      if !wanted(key) then firsts.get(key).filter(_._1 == digest).fold(film)(dated => film.copy(showtimes = LeanListing.seasonOnly(dated._2))) -> digest
      else days.fold(film.copy(showtimes = LeanListing.unread)) { read =>
        read.get(key).filter(_._1 == digest).fold(film)(dated => film.copy(showtimes = LeanListing.days(dated._2)))
      } -> digest
    }))
  }

  /** The days of the `staged` stage relays; a failed read of them is no days: each relay's are UNKNOWN (None),
   *  which its next read asks again. */
  private def stageDays(staged: Seq[(String, Int, String)]): Option[Map[(String, Int), (Int, Seq[java.time.LocalDate])]] =
    if staged.isEmpty then Some(Map.empty)
    else Try(screeningDays(staged)) match {
      case Success(read) => Some(read)
      case Failure(e) =>
        logger.warn(s"ScrapeArchiveRepository.scanLean: the days of ${staged.size} stage relays could not be read — unknown " +
          s"until the next read: ${e.getClass.getSimpleName}: ${e.getMessage}")
        daysUnread()
        None
    }

  /** Every film's first day, the season it screens in ([[LeanListing.seasonOnly]]); a failed read leaves none. */
  private def seasonFirstDays(rows: Seq[LeanListing]): Map[(String, Int), (Int, java.time.LocalDate)] =
    if rows.isEmpty then Map.empty
    else Try(firstDays(rows.map(_.cinema.displayName))) match {
      case Success(read) => read
      case Failure(e) =>
        logger.warn(s"ScrapeArchiveRepository.scanLean: the first days of ${rows.size} venues' films could not be read — " +
          s"no season until the next read: ${e.getClass.getSimpleName}: ${e.getMessage}")
        Map.empty
    }

  /** The days each of `films` — a venue, the film's place in its row and its raw title — screens on, with its showtimes'
   *  digest, by venue and place: the server reads them for those films alone (a US page of venues listing a Met relay
   *  holds ~500k showtimes, a few hundred of them the relays'). A failed read THROWS. */
  protected def screeningDays(films: Seq[(String, Int, String)]): Map[(String, Int), (Int, Seq[java.time.LocalDate])] =
    coll.fold(Map.empty[(String, Int), (Int, Seq[java.time.LocalDate])]) { c =>
      import org.bson.BsonArray
      val wanted = films.map { case (venue, index, _) => venue -> index }.toSet
      val titles = new BsonArray(films.map(_._3).distinct.map(t => BsonString(t): org.bson.BsonValue).asJava)
      val pick   = BsonDocument.parse(
        """{"$project": {"f": {"$filter": {"input": {"$map": {"input": {"$range": [0, {"$size": {"$ifNull": ["$films", []]}}]}, "as": "i",
          |  "in": {"$let": {"vars": {"f": {"$arrayElemAt": ["$films", "$$i"]}}, "in": {"i": "$$i",
          |    "t": {"$ifNull": ["$$f.movie.rawTitle", "$$f.movie.title"]}, "g": "$$f.showtimesDigest", "d": "$$f.showtimes.dateTime"}}}}},
          |  "cond": {"$in": ["$$this.t", []]}}}}}""".stripMargin)
      pick.getDocument("$project").getDocument("f").getDocument("$filter").getDocument("cond").getArray("$in").set(1, titles)
      projectedFilms(c, films.map(_._1), pick) {
        case (venue, f) if wanted(venue -> f.getInt32("i").getValue) && f.isInt32("g") =>
          val days = Option(f.get("d")).filter(_.isArray).toSeq.flatMap(_.asArray.getValues.asScala).filter(_.isDateTime)
            .map(at => utcDay(at.asDateTime.getValue))
          (f.getInt32("g").getValue, days)
      }
    }

  /** The first day each film of `venues` screens on, with its showtimes' digest, by venue and place in its row — the
   *  server reads it ($min of the film's showtimes): one date a film where its showtimes stay on the server. A film
   *  screening on no day has none. A failed read THROWS. */
  protected def firstDays(venues: Seq[String]): Map[(String, Int), (Int, java.time.LocalDate)] =
    coll.fold(Map.empty[(String, Int), (Int, java.time.LocalDate)]) { c =>
      val pick = BsonDocument.parse(
        """{"$project": {"f": {"$map": {"input": {"$range": [0, {"$size": {"$ifNull": ["$films", []]}}]}, "as": "i",
          |  "in": {"$let": {"vars": {"f": {"$arrayElemAt": ["$films", "$$i"]}}, "in": {"i": "$$i",
          |    "g": "$$f.showtimesDigest", "m": {"$min": "$$f.showtimes.dateTime"}}}}}}}}""".stripMargin)
      projectedFilms(c, venues, pick) {
        case (_, f) if f.isInt32("g") && f.isDateTime("m") => (f.getInt32("g").getValue, utcDay(f.getDateTime("m").getValue))
      }
    }

  /** `pick` (a `$project` of each row's films into `f`, each with its place `i`) run over the rows of `venues`, and
   *  every projected film `read` takes, by venue and place. A failed read THROWS. */
  private def projectedFilms[V](c: MongoCollection[StoredScrapeDto], venues: Seq[String], pick: BsonDocument)(
      read: PartialFunction[(String, BsonDocument), V]): Map[(String, Int), V] = {
    import org.bson.BsonArray
    val matched = new BsonDocument("$match", new BsonDocument("_id", new BsonDocument("$in",
      new BsonArray(venues.distinct.map(v => BsonString(v): org.bson.BsonValue).asJava))))
    val docs = Await.result(c.withDocumentClass[BsonDocument]().aggregate[BsonDocument](Seq(matched, pick))
      .batchSize(tools.MongoReplies.Default).toFuture(), ReadTimeout60s)
    docs.iterator.flatMap { d =>
      val venue = d.getString("_id").getValue
      d.getArray("f").getValues.asScala.iterator.map(_.asDocument).flatMap { f =>
        read.lift(venue -> f).map((venue, f.getInt32("i").getValue) -> _)
      }
    }.toMap
  }

  private def utcDay(epochMillis: Long): java.time.LocalDate =
    Instant.ofEpochMilli(epochMillis).atZone(java.time.ZoneOffset.UTC).toLocalDate

  /** The stored rows of the venues `keep` admits, a page at a time; `lean`: without their films' showtimes. Every
   *  venue's id first, then the rows by their ids: a row is a venue's whole listing, so a page is several round trips
   *  and a decode, and the US archive read page after page was ~6 s of every identity projection. */
  private def scanRows(keep: Cinema => Boolean, lean: Boolean)(consume: Seq[StoredScrapeDto] => Unit): tools.ScanOutcome =
    coll.fold(tools.ScanOutcome.complete) { c =>
      val ids = Vector.newBuilder[String]
      keptVenueIds(c, keep)(ids += _).andThen(rowsOf(c, ids.result(), lean)(consume))
    }

  /** The ids of the stored rows naming a venue `keep` admits, each handed to `take`: a keyset read of ids alone, a few
   *  small pages. A row whose id names no venue decodes to nothing (`StoredScrapeDto.toDomain`), kept or not. */
  private def keptVenueIds(c: MongoCollection[StoredScrapeDto], keep: Cinema => Boolean)(take: String => Unit): tools.ScanOutcome =
    tools.KeysetScan.scan[org.bson.BsonDocument](
      label          = "ScrapeArchiveRepository id batch",
      paging = tools.MongoReplies.Paging(MongoScrapeArchiveRepository.IdBatchSize, ScanAttempts, scanBackoff.toMillis),
      keyOf          = _.getString("_id").getValue,
      fetchPage      = (afterId, limit) => Await.result(
        c.withDocumentClass[org.bson.BsonDocument]().find(afterId.fold(Filters.empty())(Filters.gt("_id", _)))
          .projection(Projections.include("_id")).sort(org.mongodb.scala.model.Sorts.ascending("_id")).limit(limit)
          .batchSize(tools.MongoReplies.Default).toFuture(),
        PageReadTimeout),
      onIncomplete   = scanIncomplete
    )(page => page.iterator.map(_.getString("_id").getValue).filter(id => Cinema.byDisplayName.get(id).exists(keep)).foreach(take))

  /** The rows of `ids`, a page of FindAllBatchSize at a time, several pages side by side (`KeysetScan.byKeys`). */
  private def rowsOf(c: MongoCollection[StoredScrapeDto], ids: Seq[String], lean: Boolean)(consume: Seq[StoredScrapeDto] => Unit): tools.ScanOutcome =
    tools.KeysetScan.byKeys[StoredScrapeDto](
      label          = "ScrapeArchiveRepository keyset batch",
      keys           = ids,
      paging         = tools.MongoReplies.Paging(MongoScrapeArchiveRepository.FindAllBatchSize, ScanAttempts, scanBackoff.toMillis),
      inFlight       = MongoScrapeArchiveRepository.ScanPagesInFlight,
      fetchKeys      = page => Await.result(rowsFind(c, page, lean).toFuture(), PageReadTimeout),
      onIncomplete   = scanIncomplete
    )(consume)

  /** The find of the rows of `ids`; `lean`: without their films' showtimes, read through the lean codecs. */
  private def rowsFind(c: MongoCollection[StoredScrapeDto], ids: Seq[String], lean: Boolean): FindObservable[StoredScrapeDto] = {
    val (rows, replyBatch) =
      if lean then (c.withCodecRegistry(ScrapeArchiveCodecs.leanRegistry).find(Filters.in("_id", ids*))
                   .projection(Projections.exclude("films.showtimes")), tools.MongoReplies.ScrapeArchive)
      else (c.find(Filters.in("_id", ids*)), tools.MongoReplies.ScrapeArchiveWithShowtimes)
    rows.sort(org.mongodb.scala.model.Sorts.ascending("_id")).batchSize(replyBatch)
  }

  // Budget enough retries to outlast a tunnel restart. The proxy dies mid-run and its supervisor brings it back within
  // a couple of seconds; 3 attempts at 1s backoff could expire inside that window, turning a blip into an empty
  // corpus. 5 attempts backing off 2s→32s covers it with room to spare.
  private val ScanAttempts = 5

  private def scanIncomplete(exception: Throwable): Unit =
    logger.error(s"ScrapeArchiveRepository.scan incomplete after retries — the rows read so far are a partial " +
      s"archive, not a smaller one: ${exception.getClass.getSimpleName}: ${exception.getMessage}")
}

object MongoScrapeArchiveRepository {
  val ScanBackoff: scala.concurrent.duration.FiniteDuration = 2.seconds
  /** The row's write count, absent on a row stored before versions were kept (read as 0). */
  val VersionField = "version"

  /** The fields a blank scrape's marker is decided on — and guarded on. */
  val BarrenGuardFields: Seq[String] = Seq("scrapedAt", "lastBarren")

  /** How many times a blank scrape's marker reads and decides again when the row moved under it. */
  val BarrenWriteAttempts = 3

  /**
   * Rows per keyset page — sized by BYTES, not by row count.
   *
   * 200 was chosen as "a handful of round-trips" and still overflowed the driver.
   * An archive row is a whole venue's listing with every showtime, averaging 26–60
   * KB (measured: PL 44, UK 60, DE 26), so 200 rows is a 9–12 MB page. The
   * recursion this paging exists to avoid is per SOCKET READ, not per document, so
   * what matters is how many partial reads one message takes to arrive — and across
   * a `flyctl proxy` a multi-megabyte message takes plenty. Poland's entire
   * collection is only 12.9 MB, which is why 200 barely paged it at all and it
   * failed exactly as the unpaged version had.
   *
   * 25 keeps a page near 1 MB for every country. That is more round-trips than is
   * strictly elegant on a LAN, and irrelevant next to a read that does not complete.
   */
  val FindAllBatchSize = 25

  /** How many of [[FindAllBatchSize]]'s pages a scan reads side by side — ~1 MB each. */
  val ScanPagesInFlight = 4

  /** Ids per page of the id read that opens a scan: an id is a venue's name, so a page is small. */
  val IdBatchSize = 1000
}
