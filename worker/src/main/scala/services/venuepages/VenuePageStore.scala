package services.venuepages

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.mongodb.scala.bson.{BsonArray, BsonDocument, BsonInt32, BsonString}
import org.mongodb.scala.model.{Filters, Sorts, UpdateOptions, Updates}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture, documentToUntypedDocument}
import play.api.Logging
import services.cinemas.common.FilmDetail

/** One venue detail page: the enricher group that reads it and the page it names. */
final case class VenuePageKey(detailGroup: String, page: String) {
  def id: String = s"$detailGroup|$page"
}

/** What reading a venue page last said, and when: its detail, or that it is gone. */
final case class VenuePage(key: VenuePageKey, outcome: VenuePage.Outcome, readAt: Instant) {
  /** The freshness key this answer is stamped under: the page read (`pageRead`) or found gone (`pageGone`). */
  def answerStamp: String = outcome match {
    case VenuePage.Read(_) => EnrichDetailsTasks.pageRead(key.detailGroup, key.page)
    case VenuePage.Gone(_) => EnrichDetailsTasks.pageGone(key.detailGroup, key.page)
  }
}

object VenuePage {
  sealed trait Outcome
  /** The page was read: everything it states about the film. */
  final case class Read(detail: FilmDetail) extends Outcome
  /** The page is gone (404/410): asking again buys the same answer. */
  final case class Gone(code: Int) extends Outcome

  /** What a fetch of the page at `key` answered, read at `at`: its detail, or that it is gone; `None` for a fetch that
   *  failed for now, which says nothing of the page. */
  def answered(key: VenuePageKey, outcome: services.cinemas.common.DetailFetchOutcome, at: Instant): Option[VenuePage] =
    outcome match {
      case services.cinemas.common.DetailFetchOutcome.Fetched(detail) => Some(VenuePage(key, Read(detail), at))
      case services.cinemas.common.DetailFetchOutcome.Gone(code)      => Some(VenuePage(key, Gone(code), at))
      case services.cinemas.common.DetailFetchOutcome.Failed          => None
    }
}

/** What `venue_pages` holds of one page, in one read: its last read, if any, and what the film rows last took of it
 *  ([[VenuePageStore.land]]), if they took it since `landed` was kept. */
final case class StoredVenuePage(page: Option[VenuePage], landed: Option[FilmDetail])

/**
 * Every venue detail page read, by page (`venue_pages`): the ONE place a page's facts are written.
 * Both identity paths read it — the old one derives its film slots from it, the identity model
 * reads it as a listing's venue detail — and only [[VenuePageReader]] writes it. Storage only: when
 * a page is due, how it is fetched and what a read announces are the reader's.
 */
trait VenuePageStore {
  def get(key: VenuePageKey): Option[VenuePage]
  /** Store `page`, replacing what it held; whether the store has it now. What the rows took of the page
   *  ([[land]]) is not the read's, and outlives it. */
  def put(page: VenuePage): Boolean
  /** The page as last read and its detail as the film rows last took it ([[land]]), in ONE read: a re-read that states
   *  a field differently from what the rows took overrules it. Not the page as last READ, which is stored before its
   *  detail reaches a row and may never reach one (the row was re-keyed between the task's enqueue and its pickup) —
   *  compared with that, the read that changed was the last ever to differ, and the change was never written. */
  def stored(key: VenuePageKey): StoredVenuePage
  /** Record `detail` as what the rows took of the page; whether the store has it now. */
  def land(key: VenuePageKey, detail: FilmDetail): Boolean
  /** Every page, read through; whether the read reached every page (a failed read stops it short). */
  def foreach(onPage: VenuePage => Unit): tools.ScanOutcome
}

/** In memory, for tests and Mongo-less wiring: each page and landing kept as [[MongoVenuePageStore]] stores it, written to
 *  BSON and read back. */
final class InMemoryVenuePageStore extends VenuePageStore {
  import MongoVenuePageStore.{detailDocument, detailOf, documentOf, pageOf}
  private val pages    = new ConcurrentHashMap[String, VenuePage]()
  private val landings = new ConcurrentHashMap[String, FilmDetail]()
  def get(key: VenuePageKey): Option[VenuePage] = Option(pages.get(key.id))
  def put(page: VenuePage): Boolean = {
    val kept = pageOf(tools.BsonRoundTrip(documentOf(page))).getOrElse(throw new IllegalStateException(s"page ${page.key.id} does not read back as stored"))
    pages.put(kept.key.id, kept); true
  }
  def stored(key: VenuePageKey): StoredVenuePage = StoredVenuePage(get(key), Option(landings.get(key.id)))
  def land(key: VenuePageKey, detail: FilmDetail): Boolean = { landings.put(key.id, detailOf(tools.BsonRoundTrip(detailDocument(detail)))); true }
  def foreach(onPage: VenuePage => Unit): tools.ScanOutcome = { pages.values.asScala.toSeq.sortBy(_.key.id).foreach(onPage); tools.ScanOutcome.complete }
}

/** `venue_pages`: `{_id: "<group>|<page>", group, page, readAt, gone?, <FilmDetail fields>, landed?: {<FilmDetail fields>}}`. */
final class MongoVenuePageStore(database: MongoDatabase) extends VenuePageStore with Logging {
  private val PageReadTimeout10s = 10.seconds
  private val WriteTimeout = 10.seconds
  private val PageReadTimeout30s = 30.seconds
  private val collection: MongoCollection[Document] = database.getCollection(MongoVenuePageStore.Collection)

  def get(key: VenuePageKey): Option[VenuePage] = document(key).flatMap(MongoVenuePageStore.pageOf)

  def stored(key: VenuePageKey): StoredVenuePage = {
    val held = document(key)
    StoredVenuePage(held.flatMap(MongoVenuePageStore.pageOf),
      held.flatMap(_.get(MongoVenuePageStore.Landed)).map(landed => MongoVenuePageStore.detailOf(Document(landed.asDocument))))
  }

  private def document(key: VenuePageKey): Option[Document] =
    Await.result(collection.find(Filters.eq("_id", key.id)).headOption(), PageReadTimeout10s)

  // Every field the read states set, every one it does not unset: a replace, but for `landed`, which is not the read's.
  def put(page: VenuePage): Boolean = {
    val document = MongoVenuePageStore.documentOf(page)
    val sets     = document.toSeq.collect { case (field, value) if field != "_id" => Updates.set(field, value) }
    val unsets   = MongoVenuePageStore.ReadFields.filterNot(document.contains).map(Updates.unset)
    acknowledged(page.key, collection.updateOne(Filters.eq("_id", page.key.id), Updates.combine((sets ++ unsets)*),
      UpdateOptions().upsert(true)).toFuture())
  }

  def land(key: VenuePageKey, detail: FilmDetail): Boolean =
    acknowledged(key, collection.updateOne(Filters.eq("_id", key.id),
      Updates.set(MongoVenuePageStore.Landed, MongoVenuePageStore.detailDocument(detail).toBsonDocument)).toFuture())

  private def acknowledged(key: VenuePageKey, write: scala.concurrent.Future[org.mongodb.scala.result.UpdateResult]): Boolean =
    Try(Await.result(write, WriteTimeout)).fold(
      exception => { logger.error(s"venue_pages write failed for ${key.id}: ${exception.getMessage}"); false },
      _.wasAcknowledged())

  def foreach(onPage: VenuePage => Unit): tools.ScanOutcome =
    tools.KeysetScan.scan[Document](
      label          = "MongoVenuePageStore.foreach",
      paging = tools.MongoReplies.Paging(2000, 3, 500),
      keyOf          = _.getString("_id"),
      fetchPage      = (afterId, limit) => {
        val find = afterId.fold(collection.find())(after => collection.find(Filters.gt("_id", after)))
        Await.result(find.sort(Sorts.ascending("_id")).limit(limit).toFuture(), PageReadTimeout30s)
      },
      onIncomplete   = exception => logger.warn(s"venue_pages scan incomplete: ${exception.getMessage}")
    )(_.flatMap(MongoVenuePageStore.pageOf).foreach(onPage))
}

object MongoVenuePageStore {
  val Collection = "venue_pages"
  /** What the film rows last took of the page (`landed`): written only by `land`, and kept across a re-read. */
  private[venuepages] val Landed = "landed"
  /** Every field a read writes, so a re-read that no longer states one removes it. */
  private[venuepages] val ReadFields = Seq("gone", "synopsis", "cast", "director", "runtimeMinutes", "releaseYear", "originalTitle",
    "countries", "genres", "posterUrl", "trailerUrl", "ageRating", "format")

  private[services] def documentOf(page: VenuePage): Document = {
    val base = Document("_id" -> page.key.id, "group" -> page.key.detailGroup, "page" -> page.key.page,
      "readAt" -> new java.util.Date(page.readAt.toEpochMilli))
    page.outcome match {
      case VenuePage.Gone(code)     => base ++ Document("gone" -> code)
      case VenuePage.Read(detail)   => base ++ detailDocument(detail)
    }
  }

  private[venuepages] def detailDocument(d: FilmDetail): Document = {
    def strings(values: Seq[String]) = BsonArray.fromIterable(values.map(BsonString(_)))
    val fields = Seq(
      d.synopsis.map("synopsis" -> BsonString(_)),
      Option.when(d.cast.nonEmpty)("cast" -> strings(d.cast)),
      Option.when(d.director.nonEmpty)("director" -> strings(d.director)),
      d.runtimeMinutes.map("runtimeMinutes" -> BsonInt32(_)),
      d.releaseYear.map("releaseYear" -> BsonInt32(_)),
      d.originalTitle.map("originalTitle" -> BsonString(_)),
      Option.when(d.countries.nonEmpty)("countries" -> strings(d.countries)),
      Option.when(d.genres.nonEmpty)("genres" -> strings(d.genres)),
      d.posterUrl.map("posterUrl" -> BsonString(_)),
      d.trailerUrl.map("trailerUrl" -> BsonString(_)),
      d.ageRating.map("ageRating" -> BsonString(_)),
      Option.when(d.format.nonEmpty)("format" -> strings(d.format))
    ).flatten
    Document(BsonDocument(fields))
  }

  private[venuepages] def pageOf(d: Document): Option[VenuePage] = for {
    group  <- d.get("group").map(_.asString.getValue)
    page   <- d.get("page").map(_.asString.getValue)
    readAt <- d.get("readAt").map(v => Instant.ofEpochMilli(v.asDateTime.getValue))
  } yield {
    val outcome = d.get("gone").map(_.asInt32.getValue).fold[VenuePage.Outcome](VenuePage.Read(detailOf(d)))(VenuePage.Gone(_))
    VenuePage(VenuePageKey(group, page), outcome, readAt)
  }

  private[venuepages] def detailOf(d: Document): FilmDetail =
    FilmDetail(
      synopsis = string(d, "synopsis"), cast = strings(d, "cast"), director = strings(d, "director"),
      runtimeMinutes = int(d, "runtimeMinutes"), releaseYear = int(d, "releaseYear"), originalTitle = string(d, "originalTitle"),
      countries = strings(d, "countries"), genres = strings(d, "genres"), posterUrl = string(d, "posterUrl"),
      trailerUrl = string(d, "trailerUrl"), ageRating = string(d, "ageRating"), format = strings(d, "format").toList)

  private def string(d: Document, k: String): Option[String] = d.get(k).map(_.asString.getValue)
  private def int(d: Document, k: String): Option[Int]       = d.get(k).map(_.asInt32.getValue)
  private def strings(d: Document, k: String): Seq[String]   =
    d.get(k).map(_.asArray.getValues.asScala.map(_.asString.getValue).toSeq).getOrElse(Nil)
}
