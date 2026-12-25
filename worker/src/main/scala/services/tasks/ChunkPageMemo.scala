package services.tasks

import java.time.Clock

import scala.concurrent.duration.*
import scala.util.Try

import org.mongodb.scala.{Document, MongoDatabase}
import play.api.Logging
import tools.{DocCodec, DocumentExpiry, InMemoryStoreDocuments, KeyedStore, MongoStoreDocuments, StoreDocuments, StoreReader, StoreWriter}

/** A chunk's last page and what it parsed to, by (cinema, chunk key): what lets a page identical to
 *  the last one skip its parse (`ScrapeChunkWork`). A memo that cannot answer answers None, and the
 *  page is parsed — it is a saving, never an input. */
trait ChunkPageMemo {
  def recall(cinema: String, key: String): Option[ChunkPageMemo.Entry]
  def remember(cinema: String, key: String, entry: ChunkPageMemo.Entry): Unit
}

object ChunkPageMemo {
  /** `page` is the page's fingerprint ([[digest]]), `parser` what parsed it (`PagedChunkScraper.pageParser`), `slice` the parse, encoded. */
  final case class Entry(page: String, parser: String, slice: String)

  /** No memo: every page parsed. */
  val none: ChunkPageMemo = new ChunkPageMemo {
    def recall(cinema: String, key: String): Option[Entry] = None
    def remember(cinema: String, key: String, entry: Entry): Unit = ()
  }

  /** What a page's memo says to do with it: its slice stands, or the page is parsed again (and why, as the metric's outcome). */
  sealed trait Judgement
  final case class Reuse(slice: String)      extends Judgement
  final case class Reparse(outcome: String)  extends Judgement

  /** The memo's entry for a page against the page's digest and the parser reading it now. */
  def judge(known: Option[Entry], digest: String, parser: String): Judgement = known match {
    case Some(entry) if entry.page == digest && entry.parser == parser => Reuse(entry.slice)
    case Some(entry) if entry.page != digest                           => Reparse(ChunkPageMemoMetrics.Changed)
    case Some(_)                                                       => Reparse(ChunkPageMemoMetrics.Parser)
    case None                                                          => Reparse(ChunkPageMemoMetrics.New)
  }

  /** A page's fingerprint: its length and `String.hashCode`, which the JVM computes vectorized. SHA-256
   *  over the page's UTF-8 bytes cost about as much as the parse it spared (2.4% + 2.0% of the US
   *  worker's CPU, JFR 2026-10-01). A collision — one in 2^32 for a changed page of the same length —
   *  reuses the old parse until the page changes again. */
  def digest(page: String): String = s"${page.length}:${page.hashCode}"
}

/** The memo over its rows, one small document per (cinema, chunk key): Mongo and in-memory differ only
 *  in the rows. A read that fails answers None (logged at WARN) and a write that fails is logged — a saving, never an input. */
class KeyedChunkPageMemo(rows: StoreReader[String, ChunkPageMemo.Entry] & StoreWriter[String, ChunkPageMemo.Entry]) extends ChunkPageMemo with Logging {
  private def id(cinema: String, key: String) = s"$cinema|$key"

  def recall(cinema: String, key: String): Option[ChunkPageMemo.Entry] =
    tools.WarnedRead.option(logger, s"scrape_chunk_pages read of $cinema/$key")(rows.get(id(cinema, key))).flatten

  def remember(cinema: String, key: String, entry: ChunkPageMemo.Entry): Unit =
    Try(rows.put(id(cinema, key), entry)).failed.foreach(e => logger.error(s"scrape_chunk_pages write for $cinema/$key failed: ${e.getMessage}"))
}

object KeyedChunkPageMemo {
  /** `{_id: cinema|key, page, parser, slice, at}`, `at` when it was written by `clock`. */
  def codec(clock: Clock): DocCodec[ChunkPageMemo.Entry] = new DocCodec[ChunkPageMemo.Entry] {
    def encode(entry: ChunkPageMemo.Entry): Document =
      Document("page" -> entry.page, "parser" -> entry.parser, "slice" -> entry.slice, Stamp -> new java.util.Date(clock.millis()))
    def decode(d: Document): Option[ChunkPageMemo.Entry] =
      for { page <- d.get("page").map(_.asString.getValue); parser <- d.get("parser").filter(_.isString).map(_.asString.getValue)
            slice <- d.get("slice").map(_.asString.getValue) } yield ChunkPageMemo.Entry(page, parser, slice)
    override def stampField: Option[String] = Some(Stamp)
  }

  /** When a row was written: what its TTL expires on. */
  val Stamp = "at"
}

/** The memo in a map: tests, and a worker without Mongo. */
final class InMemoryChunkPageMemo(clock: Clock) extends KeyedChunkPageMemo(KeyedStore.text(new InMemoryStoreDocuments(), KeyedChunkPageMemo.codec(clock)))

/** The memo in Mongo (`scrape_chunk_pages`), because a worker restarts on every deploy, many times
 *  between two scrapes of a venue: each document gone a week after it was last written — a day page
 *  outlives its date by that at most. */
final class MongoChunkPageMemo(db: Option[MongoDatabase], clock: Clock) extends KeyedChunkPageMemo(
  KeyedStore.text(db.fold[StoreDocuments](StoreDocuments.Absent)(d => MongoStoreDocuments.of(d.getCollection(MongoChunkPageMemo.Collection),
    expiry = Some(DocumentExpiry(KeyedChunkPageMemo.Stamp, MongoChunkPageMemo.PageMemoTtl)))), KeyedChunkPageMemo.codec(clock)))

object MongoChunkPageMemo {
  private val PageMemoTtl = 7.days
  val Collection = "scrape_chunk_pages"
}
