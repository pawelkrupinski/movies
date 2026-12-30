package services

import scala.concurrent.Await
import scala.jdk.CollectionConverters.*
import scala.concurrent.duration.*

import org.mongodb.scala.model.{Filters, Updates}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, documentToUntypedDocument}
import play.api.Logging
import tools.{HttpFetch, HttpReply, MongoTtlIndex, RememberingDetailFetch, TtlIndexMismatches}

/**
 * [[HttpFetch]] decorator that caches successful GET bodies in the ONE Mongo collection every chain
 * shares (`detail_cache`, keyed `<chain>|<url>`, each document expiring at its own `expireAt`, its body gzipped) — the cross-server analogue
 * of [[tools.CachingDetailFetch]]. Several worker servers share one cache, so a
 * cinema chain's per-film detail page is fetched once per TTL across the WHOLE
 * fleet rather than once per process. Used for the national chains' detail fetch
 * (Helios `/api/movie/{id}`, Cinema City film pages), whose detail is identical
 * across the chain's many locations.
 *
 * Successes and permanent (404/410) failures are cached, nothing else (`get` throws on failure exactly like the
 * underlying fetch, so a transient blip isn't pinned for the TTL). A `null` db
 * disables caching — every call passes straight through. On a cold cache several
 * servers may each fetch+store the same URL once (last write wins); steady state
 * is one fetch per URL per TTL fleet-wide.
 */
class MongoCachingDetailFetch(
  underlying:     HttpFetch,
  db:             Option[MongoDatabase],
  ttl:            FiniteDuration,
  // Whose cache a document is: the key's prefix. Every chain shares the one collection, its own TTL
  // riding on each document (`expireAt`) rather than on a per-collection index — which is what once
  // made two chains sharing a collection silently run on one's expiry (Helios 2h, Cinema City 6h).
  chain:          DetailCacheChain,
  // Where a TTL index this cache could not bring into line is recorded — the process's
  // one set, which the worker's gauge reads.
  ttlMismatches:  TtlIndexMismatches,
  // What `fetchedAt`/`expireAt` are stamped from, and what a cached document's expiry is judged against.
  clock:          java.time.Clock
) extends RememberingDetailFetch(underlying) with Logging {
  private val ReadTimeout = 10.seconds

  private val coll: Option[MongoCollection[Document]] = db.map(_.getCollection(MongoCachingDetailFetch.Collection).withWriteConcern(tools.MongoWriteConcerns.Bookkeeping)) // a cache: a lost entry is fetched again

  // TTL index reconciled in a daemon thread so construction never blocks on Mongo.
  //
  // `MongoTtlIndex.reconcile` RATHER THAN A BARE `createIndex`, because a bare one cannot
  // change an expiry that already exists — it is rejected with `IndexOptionsConflict` and
  // the collection keeps reaping on the OLD ttl. So every past change to one of these
  // durations silently did not take on any collection that had already been indexed: the
  // constructor argument said 2h and Mongo went on expiring at 6h, with one warning line
  // to show for it. See that helper's comment for the same defect in two other places.
  // One index for every chain, expiring each document AT its `expireAt`: whatever TTL a chain asks
  // for is written on the documents, so no two owners ever disagree about the index.
  coll.foreach(c => tools.OffThreadInit.start("detail-cache-init")(
    MongoTtlIndex.reconcile(c, "expireAt", 0L, "Detail-cache", ttlMismatches)))

  // A remembered 404/410 is stored here, not only in-process: one server learning a page is gone spares the whole
  // fleet, which is the point of this class. Without a database nothing is remembered: every GET passes through.
  protected def remembered(url: String): Option[Either[Int, HttpReply]] = coll.flatMap(cached(_, url))

  protected def remember(url: String, outcome: Either[Int, HttpReply]): Unit = coll.foreach(store(_, url, outcome))

  /** `Right(reply)` for a cached success, `Left(status)` for a remembered permanent
   *  failure, `None` for a URL this cache has nothing to say about. A document with
   *  neither field reads as `None` — the safe direction, since it just re-fetches. */
  private def cached(c: MongoCollection[Document], url: String): Option[Either[Int, HttpReply]] =
    // Not past its own expiry, whatever the TTL reaper (a ~60s sweep) has got round to.
    tools.WarnedRead.option(logger, s"Detail-cache read of $url")(
      Await.result(c.find(Filters.and(Filters.eq("_id", idOf(url)), Filters.gt("expireAt", java.util.Date.from(clock.instant())))).headOption(), ReadTimeout))
      .flatten
      .flatMap { document =>
        // The plain fields first: this code's every write leaves exactly one of the three, so a `body` or `goneStatus`
        // beside a `bodyGzip` is the later write of a pod running the code from before compression (2026-10-12) — a
        // rollback — which `$set` its own field and left the gzip. Such documents expire within one TTL of it.
        Option(document.getString("body")).map(body => Right(replyOf(document, body)))
          .orElse(Option(document.getInteger("goneStatus")).map(status => Left(status.intValue())))
          .orElse(document.get("bodyGzip").flatMap(stored => tools.WarnedRead.option(logger, s"Detail-cache body of $url")(tools.GzipText.decompress(stored.asBinary().getData)))
            .map(body => Right(replyOf(document, body))))
      }

  /** The body with what its first read said about itself (a document from before those fields has neither: plain body). */
  private def replyOf(document: Document, body: String): HttpReply =
    HttpReply(body, document.get("contentType").map(_.asString().getValue),
      document.get("answeredBy").map(_.asArray().getValues.asScala.map(_.asString().getValue).toList).getOrElse(Nil))

  // A body is stored gzipped ([[tools.GzipText]]): a refresh past a document's `expireAt` re-inserts it whole, so its size
  // is paid in oplog once per URL per TTL -- a Flicks film page is 200-370 KB of HTML (`kinowo_us.detail_cache`, measured
  // 2026-10-12: ~300 KB per insert, 107 MB/h of oplog) and ~25 KB gzipped. The whole page rather than the parsed fields,
  // because this is an [[HttpFetch]]: a reader gets back exactly the string the site sent, hit or miss.
  private def store(c: MongoCollection[Document], url: String, outcome: Either[Int, HttpReply]): Unit =
    tools.MongoDetachedWrite.start {
      val payload = outcome.fold(
        status => Updates.combine(Updates.set("goneStatus", status), Updates.unset("bodyGzip"), Updates.unset("body"),
                                  Updates.unset("contentType"), Updates.unset("answeredBy")),
        reply  => Updates.combine(Updates.set("bodyGzip", new org.bson.BsonBinary(tools.GzipText.compress(reply.body))),
                                  Updates.unset("body"), Updates.unset("goneStatus"),
                                  reply.contentType.fold[org.bson.conversions.Bson](Updates.unset("contentType"))(Updates.set("contentType", _)),
                                  if reply.answeredBy.isEmpty then Updates.unset("answeredBy")
                                  else Updates.set("answeredBy", reply.answeredBy.asJava)))
      val now = clock.millis()
      c.updateOne(
        Filters.eq("_id", idOf(url)),
        Updates.combine(
          payload,
          Updates.set("fetchedAt", new java.util.Date(now)),
          Updates.set("expireAt", new java.util.Date(now + ttl.toMillis))
        ),
        new com.mongodb.client.model.UpdateOptions().upsert(true)
      )
    }(exception => logger.debug(s"Detail-cache write failed for $url: ${exception.getMessage}"))

  private def idOf(url: String): String = s"${chain.name}|$url"
}

/** A chain whose detail pages [[MongoCachingDetailFetch]] caches: the prefix of its documents' keys. */
final case class DetailCacheChain(name: String)

object MongoCachingDetailFetch {
  /** The one collection every chain's detail cache shares. */
  val Collection = "detail_cache"
}
