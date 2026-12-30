package services.tasks

import java.time.Instant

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
  /** `entry` remembered for the chunk, stamped `at` (the unit of work's one instant: its TTL expires on it). */
  def remember(cinema: String, key: String, entry: ChunkPageMemo.Entry, at: Instant): Unit
}

object ChunkPageMemo {
  /** `page` is the page's fingerprint ([[digest]]), `parser` what parsed it (`PagedChunkScraper.pageParser`), `slice` the parse, encoded. */
  final case class Entry(page: String, parser: String, slice: String)

  /** No memo: every page parsed. */
  val none: ChunkPageMemo = new ChunkPageMemo {
    def recall(cinema: String, key: String): Option[Entry] = None
    def remember(cinema: String, key: String, entry: Entry, at: Instant): Unit = ()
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
class KeyedChunkPageMemo(rows: StoreReader[String, KeyedChunkPageMemo.Row] & StoreWriter[String, KeyedChunkPageMemo.Row])
    extends ChunkPageMemo with Logging {
  private def id(cinema: String, key: String) = s"$cinema|$key"

  def recall(cinema: String, key: String): Option[ChunkPageMemo.Entry] =
    tools.WarnedRead.option(logger, s"scrape_chunk_pages read of $cinema/$key")(rows.get(id(cinema, key))).flatten.map(_.entry)

  def remember(cinema: String, key: String, entry: ChunkPageMemo.Entry, at: Instant): Unit =
    Try(rows.put(id(cinema, key), KeyedChunkPageMemo.Row(entry, at)))
      .failed.foreach(e => logger.error(s"scrape_chunk_pages write for $cinema/$key failed: ${e.getMessage}"))
}

object KeyedChunkPageMemo {
  /** A stored entry and when it was written: the caller's instant, so the codec reads no clock of its own. */
  final case class Row(entry: ChunkPageMemo.Entry, at: Instant)

  /** `{_id: cinema|key, page, parser, slice, at}`, `at` when it was written. One without `at` is no row: a saving, never an input. */
  val Codec: DocCodec[Row] = new DocCodec[Row] {
    def encode(row: Row): Document =
      Document("page" -> row.entry.page, "parser" -> row.entry.parser, "slice" -> row.entry.slice, Stamp -> java.util.Date.from(row.at))
    def decode(d: Document): Option[Row] =
      for  page <- d.get("page").map(_.asString.getValue); parser <- d.get("parser").filter(_.isString).map(_.asString.getValue)
            slice <- d.get("slice").map(_.asString.getValue)
            at    <- d.get(Stamp).filter(_.isDateTime).map(v => Instant.ofEpochMilli(v.asDateTime.getValue)) 
      yield Row(ChunkPageMemo.Entry(page, parser, slice), at)
    override def stampField: Option[String] = Some(Stamp)
  }

  /** When a row was written: what its TTL expires on. */
  val Stamp = "at"
}

/** The memo in a map: tests, and a worker without Mongo. */
final class InMemoryChunkPageMemo extends KeyedChunkPageMemo(KeyedStore.text(new InMemoryStoreDocuments(), KeyedChunkPageMemo.Codec))

/** The memo in Mongo (`scrape_chunk_pages`), because a worker restarts on every deploy, many times
 *  between two scrapes of a venue: each document gone a week after it was last written — a day page
 *  outlives its date by that at most. Written `{w:1, j:false}` ([[tools.MongoWriteConcerns.Bookkeeping]]): a row is
 *  a saving, never an input, so a crash losing the last unjournaled ones only re-parses those pages. */
final class MongoChunkPageMemo(db: Option[MongoDatabase]) extends KeyedChunkPageMemo(
  KeyedStore.text(db.fold[StoreDocuments](StoreDocuments.Absent)(d => MongoStoreDocuments.of(
    d.getCollection(MongoChunkPageMemo.Collection).withWriteConcern(tools.MongoWriteConcerns.Bookkeeping),
    expiry = Some(DocumentExpiry(KeyedChunkPageMemo.Stamp, MongoChunkPageMemo.PageMemoTtl)))), KeyedChunkPageMemo.Codec))

object MongoChunkPageMemo {
  private val PageMemoTtl = 7.days
  val Collection = "scrape_chunk_pages"
}
