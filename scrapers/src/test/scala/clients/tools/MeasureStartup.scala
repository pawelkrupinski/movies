package clients.tools

import models.StoredMovieRecord

import services.evidence.LatestTitleYear


import com.github.benmanes.caffeine.cache.Caffeine
import models.MovieRecord
import org.bson.Document
import org.mongodb.scala.{MongoClient, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import services.movies.{MovieCodecs, StoredMovieDto}
import _root_.tools.ToolMongoAddress

import scala.concurrent.{Await, Promise}
import scala.concurrent.duration.*
import services.movies.SingleCountryNormalizer.titleNormalizer
import scala.util.control.NonFatal

/**
 *  Measures every phase of the boot hydrate path against the live Mongo
 *  cluster so we can see exactly where the seconds go. Reports each phase
 *  in ms; the sum equals what production sees when `Wiring.start()` runs.
 *
 *  Phases:
 *
 *    1. MongoClient construction — driver init, no I/O.
 *    2. First Mongo round-trip — `countDocuments` on `movies`. This is the
 *       startup probe `MongoConnection.init` does. Captures DNS + TLS +
 *       replica-set handshake + one round-trip.
 *    3. `find().toFuture()` wall time — full cursor drain of `movies`
 *       collection, including driver-side BSON decoding into the typed DTO.
 *    4. Per-document wall time — same query via the streaming Observable,
 *       so we get "time from cursor open until N-th document arrives". The
 *       gap between successive documents tells us if it's network-bound (steady)
 *       or batched (stepped at 101/201/…). Reported as first / median /
 *       last document arrival time relative to cursor open.
 *    5. `StoredMovieDto.toDomain` mapping — pure-Scala fold over the
 *       decoded DTOs. Builds `Map[Source, SourceData]` per row.
 *    6. Caffeine populate — `put` every row into a fresh cache.
 *    7. Total wall time end-to-end.
 *
 *  Run:
 *    scripts/with-prod-mongo.sh sbt 'scrapers/Test/runMain clients.tools.MeasureStartup'
 */
// `def main` rather than `extends App` deliberately — `App` runs the whole
// body inside the class's `<clinit>`, so a Mongo connect timeout surfaces
// as `ExceptionInInitializerError` (real cause buried) AND fires a
// `[fatal]` event into Sentry via the logback appender Play wires up.
// Running in a real `main` keeps the failure a normal `TimeoutException`
// and the try/catch below exits the JVM cleanly instead of throwing
// across the JVM boundary.
object MeasureStartup {
  // The latest year a title may name (`LatestTitleYear`), read off this clock once: the run is one unit of work.
  private given LatestTitleYear = LatestTitleYear.of(java.time.Clock.systemUTC())

  private def ms(nanos: Long): String = f"${nanos / 1e6}%9.2f ms"
  private def fmt(label: String, nanos: Long): Unit =
    println(f"  ${label}%-50s ${ms(nanos)}")

  /** `body` and the nanoseconds it took. */
  private def timed[A](body: => A): (A, Long) = {
    val stopwatch = tools.Stopwatch.start()
    val result    = body
    (result, stopwatch.elapsed.toNanos)
  }

  def main(args: Array[String]): Unit = {
    val mongo  = ToolMongoAddress.orExit(_root_.settings.ProcessConfiguration.resolve())
    val dbName = mongo.database.value

    println(s"\nMeasureStartup → $dbName\n")

    val (client, constructNanos) = timed(MongoClient(mongo.uri.value))
    try {
      val db: MongoDatabase = client.getDatabase(dbName).withCodecRegistry(MovieCodecs.registry)
      fmt("1. MongoClient construction (no I/O)", constructNanos)
      val count   = hydratePath(db, constructNanos)
      val rawRows = rawBaseline(db, count)
      discoveryAndParallelProbes(db, rawRows)
    } catch {
      case NonFatal(exception) =>
        System.err.println(s"MeasureStartup aborted: ${exception.getClass.getSimpleName}: ${Option(exception.getMessage).getOrElse("")}")
        sys.exit(2)
    } finally {
      client.close()
    }
  }

  /** Phases 2-6, the boot hydrate path: the first round trip, the cursor drain, the streamed find, the DTO conversion, the cache populate. */
  private def hydratePath(db: MongoDatabase, constructNanos: Long): Long = {
    val movies: MongoCollection[StoredMovieDto] = db.getCollection[StoredMovieDto]("movies")
    val (count, rttNanos) = timed(Await.result(movies.countDocuments().toFuture(), 30.seconds))
    fmt(s"2. countDocuments() — first RTT, $count documents", rttNanos)
    val (rows, drainNanos) = timed(Await.result(movies.find().toFuture(), 60.seconds))
    fmt(s"3. find().toFuture() — full cursor drain (${rows.size} documents)", drainNanos)
    val streamNanos = streamedFind(movies)
    val (converted, convertNanos) = timed(rows.map(StoredMovieDto.toDomain(_, titleNormalizer)))
    fmt(s"5. StoredMovieDto.toDomain × ${rows.size}", convertNanos)
    val populateNanos = caffeinePopulate(converted)
    println()
    fmt("TOTAL boot hydrate path", constructNanos + rttNanos + drainNanos + streamNanos + convertNanos + populateNanos)

    println()
    println(f"   per-row find().toFuture():   ${drainNanos.toDouble / rows.size / 1e6}%6.3f ms")
    println(f"   per-row stream + decode:      ${streamNanos.toDouble / rows.size / 1e6}%6.3f ms")
    println(f"   per-row toDomain mapping:     ${convertNanos.toDouble / rows.size / 1e6}%6.3f ms")
    println(f"   per-row Caffeine populate:    ${populateNanos.toDouble / rows.size / 1e6}%6.3f ms")
    count
  }

  /** Phase 4: per-document timing via a streaming Observable; the stream's total wall time. */
  private def streamedFind(movies: MongoCollection[StoredMovieDto]): Long = {
    val cursorOpen = tools.Stopwatch.start()
    val timings    = collection.mutable.ArrayBuffer.empty[Long]
    val streamDone = Promise[Unit]()
    val (_, total) = timed {
      movies.find().subscribe(
        (_: StoredMovieDto) => timings += cursorOpen.elapsed.toNanos,
        (exception: Throwable)     => { System.err.println(s"   stream error: ${exception.getMessage}"); streamDone.tryFailure(exception) },
        ()                  => streamDone.trySuccess(())
      )
      Await.result(streamDone.future, 60.seconds)
    }
    fmt(s"4. streamed find() — first document arrives at",   timings.head)
    fmt(s"   streamed find() — median document arrives at",  timings.sorted.apply(timings.size / 2))
    fmt(s"   streamed find() — last document arrives at",    timings.last)
    fmt(s"   streamed find() — total wall time",        total)
    total
  }

  /** Phase 6: Caffeine populate. String key matches Caffeine's HashMap-based put cost; the real CacheKey is a private case class in
   *  services.movies and isn't worth exposing just for the probe. Allocations dominate either way. */
  private def caffeinePopulate(converted: Seq[StoredMovieRecord]): Long = {
    val cache = Caffeine.newBuilder().build[String, MovieRecord]()
    val (_, nanos) = timed(converted.foreach(r => cache.put(r.title + " " + r.year.fold("")(_.toString), r.record)))
    fmt(s"6. Caffeine populate × ${converted.size}", nanos)
    nanos
  }

  /** Phase 7: payload-size + raw-document baseline. The collStats.size value tells us total bytes on disk; a `find()` returning untyped
   *  `Document` (no BSON-macro decode into the typed DTO) isolates raw transfer + light decode from the codec-heavy phase 3 number.
   *  Together they explain whether wall time is network-bound or decode-bound. Returns the raw rows. */
  private def rawBaseline(db: MongoDatabase, count: Long): Seq[org.mongodb.scala.Document] = {
    val stats = Await.result(
      db.runCommand(Document.parse(s"""{"collStats":"movies"}""")).toFuture(),
      10.seconds
    )
    def numberField(name: String): Long = stats.get(name) match {
      case Some(v: org.bson.BsonInt32)  => v.getValue.toLong
      case Some(v: org.bson.BsonInt64)  => v.getValue
      case Some(v: org.bson.BsonDouble) => v.getValue.toLong
      case _                            => 0L
    }
    val sizeBytes    = numberField("size")
    val storageBytes = numberField("storageSize")
    println()
    println(f"  movies collStats: size=${sizeBytes / 1024.0 / 1024.0}%.1f MB  storage=${storageBytes / 1024.0 / 1024.0}%.1f MB  avgDocument=${sizeBytes.toDouble / count / 1024.0}%.1f KB")

    val rawColl = db.getCollection("movies")
    val (rawRows, rawNanos) = timed(Await.result(rawColl.find().toFuture(), 60.seconds))
    fmt(s"   raw Document find() — no DTO codec, ${rawRows.size} documents", rawNanos)
    rawRows
  }

  /** Phase 8: the `_id`-only discovery find, then parallel `_id`-range cursors. If the bottleneck is per-cursor server-side latency
   *  (Atlas serializing a single response), N concurrent ranged finds should cut wall time by ~N; if it is cluster-level throughput,
   *  they take roughly the same wall time as one. Discovery fast means "discover + N ranged finds" costs one extra round trip. */
  private def discoveryAndParallelProbes(db: MongoDatabase, rawRows: Seq[org.mongodb.scala.Document]): Unit = {
    val rawColl = db.getCollection("movies")
    val (idsOnly, discoveryNanos) = timed(Await.result(
      rawColl.find().projection(org.mongodb.scala.model.Projections.include("_id")).toFuture(),
      60.seconds
    ))
    fmt(s"8. _id-only projection find() — ${idsOnly.size} documents", discoveryNanos)
    Seq(2, 4, 8).foreach(parallelProbe(db, rawRows, _))
  }

  private def parallelProbe(db: MongoDatabase, rawRows: Seq[org.mongodb.scala.Document], n: Int): Long = {
    val ids: List[String] = rawRows.iterator
      .flatMap(_.get[org.mongodb.scala.bson.BsonString]("_id"))
      .map(_.getValue)
      .toList.sorted
    val chunks = ids.grouped(math.ceil(ids.size.toDouble / n).toInt).toList
    val rangedColl = db.getCollection[StoredMovieDto]("movies")
    val tStart = tools.Stopwatch.start()
    import scala.concurrent.ExecutionContext.Implicits.global
    val futures: List[scala.concurrent.Future[Seq[StoredMovieDto]]] = chunks.map { chunk =>
      val first = chunk.head
      val last  = chunk.last
      rangedColl.find(
        org.mongodb.scala.model.Filters.and(
          org.mongodb.scala.model.Filters.gte("_id", first),
          org.mongodb.scala.model.Filters.lte("_id", last)
        )
      ).toFuture()
    }
    val combined: scala.concurrent.Future[List[Seq[StoredMovieDto]]] = scala.concurrent.Future.sequence(futures)
    val rs: List[Seq[StoredMovieDto]] = Await.result(combined, 60.seconds)
    val total = rs.map(_.size).sum
    val elapsed = tStart.elapsed.toNanos
    println(f"  ${"7. parallel find() × " + n + s" — $total documents"}%-50s ${ms(elapsed)}")
    elapsed
  }
}
