package scripts

import services.lookupfill.TmdbNormalizer, services.tmdb.{MongoTmdbDocuments, TmdbKind, TmdbStore}
import clients.HttpTmdbClient
import models.{Country, TmdbId}
import org.bson.{BsonDocument, BsonValue}
import org.mongodb.scala.model.{Filters, Projections, Sorts}
import org.mongodb.scala.{MongoDatabase, ObservableFuture}

import tools.{CommandLine, HttpStatusException, ReplyTap, Sleep, Stopwatch}

import java.time.Clock
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/**
 * Reads again, from TMDB, every stored film record (`tmdb_films`) filed before the identity store kept a record's
 * top-billed cast (f1b4f51c6, 2026-10-06), its `original_language` (f48ab8001, 2026-10-19) and its genres (2026-10-19),
 * so the cast evidence (`services.identity.CastEvidence`) and the language and genre reads see them. Each read is the one request the agreement's
 * record re-read makes (`TmdbClient.readRecordAgain`: `/movie/{id}?language=<country's>&append_to_response=credits,release_dates`)
 * through the identity store's normalizing fetch, which files the record's localized partial in today's shape.
 *
 * Which records: those whose localized partial lacks `original_language` or `genres`. Those fields are the mark of a
 * record read by code that keeps all three (TMDB states both of every film, `genres` an empty list at worst): a record
 * carrying them and no cast is one TMDB credits no one on, and is not asked again — so a
 * run is RESUMABLE (an interrupted one picks up where it stopped) and a second run reads nothing. `--current-only`
 * (the default) narrows to the records current listings and screenings read: every film a current model family's
 * questions name (`identity_model_families.films` / `reads.films`) and the TMDB film of every film row with
 * screenings (`screenings.filmId` → `movies.tmdbId`). `--all` reads every stale record.
 *
 * Pacing: a fixed pool of [[Workers]] workers at about [[PerSecond]] requests a second in all (the live workers share
 * TMDB's ~50 req/s limit with it). A 429 or 503 that outlasts the client's own retries halves the workers allowed at
 * once (at most once per [[Backoff]]), waits a [[Backoff]], and asks that record again later — up to [[MaxAttempts]].
 * Throughput is printed at the end.
 *
 * ==Running it== (the country's own database, `Country.mongoDb`; prod through `scripts/with-prod-mongo.sh`'s tunnel, the
 * secrets from the vault, plain `sbt`: a kept `scripts/sbt-warm` server reads the environment it started with, never
 * this call's — stop it first)
 * {{{
 *   scripts/sbt-warm --stop
 *   secrets run movies MONGODB_URI -- scripts/with-prod-mongo.sh \
 *     sbt "worker/Test/runMain scripts.TmdbRecordBackfill pl --dry-run"
 *   secrets run movies TMDB_API_KEY MONGODB_URI -- scripts/with-prod-mongo.sh \
 *     sbt "worker/Test/runMain scripts.TmdbRecordBackfill pl"
 * }}}
 * Run it only once the country's worker runs a build that keeps `original_language` (f48ab8001) and genres, and reads
 * cast as a tie-break only (the `cast-tiebreak` change): an older worker refiling a record drops them again, and under
 * the older cast rule the filled casts take a wrong film (UK "Straight Talk: A Tribute to Dolly Parton"). The worker
 * keeps the films it read in a cache it assumes only it writes (`CachedTmdbDocuments`): restart the country's worker
 * after a run so its model reads the refiled records.
 */
object TmdbRecordBackfill {

  val Workers: Int        = 10
  val PerSecond: Double   = 30
  val Backoff: FiniteDuration = 5.seconds
  val MaxAttempts: Int    = 5
  /** The statuses that say "too fast": TMDB's rate limit, and its overloaded edge. */
  val Refusals: Set[Int]  = Set(429, 503)

  // ── what is stored, and what is current ─────────────────────────────────────────────────────

  /** One stored record's localized partial: whether it carries a cast, an `original_language` and `genres`. */
  final case class RecordState(id: TmdbId, hasCast: Boolean, hasLanguage: Boolean, hasGenres: Boolean) {
    /** Filed by code that keeps all three: read again, it would file nothing new. */
    def current: Boolean = hasLanguage && hasGenres
  }

  object RecordState {
    /** Off a `tmdb_films` document (`local` the localized partial `TmdbNormalizer.minimal` filed); none for a document
     *  that holds no localized partial — a film only a search named, no record of TMDB's read. */
    def of(id: String, document: BsonDocument): Option[RecordState] =
      id.toIntOption.zip(Option(document.get(TmdbStore.Partial.Local.field)).filter(_.isDocument).map(_.asDocument)).map { case (film, local) =>
        val cast = Option(local.get("credits")).filter(_.isDocument).flatMap(c => Option(c.asDocument.get("cast"))).filter(_.isArray)
        RecordState(TmdbId(film), hasCast = cast.exists(!_.asArray.isEmpty), hasLanguage = local.containsKey("original_language"),
          hasGenres = local.containsKey("genres"))
      }
  }

  /** Every stored record's state. */
  trait StoredRecords { def all(): Seq[RecordState] }

  /** The TMDB films current listings and screenings read. */
  trait CurrentFilms { def ids(): Set[TmdbId] }

  /** What a run reads, and the counts it prints. */
  final case class Selection(records: Int, lackingCast: Int, lackingLanguage: Int, lackingGenres: Int, inScope: Int, toRead: Seq[TmdbId])

  /** The records to read again: those `scope` holds (every one without it) whose partial is not [[RecordState.current]]. */
  def select(records: Seq[RecordState], scope: Option[Set[TmdbId]]): Selection = {
    val scoped = scope.fold(records)(current => records.filter(r => current.contains(r.id)))
    Selection(records.size, records.count(!_.hasCast), records.count(!_.hasLanguage), records.count(!_.hasGenres), scoped.size,
      scoped.filterNot(_.current).map(_.id).sorted)
  }

  // ── pacing ──────────────────────────────────────────────────────────────────────────────────

  /** At most `limit` reads at once, halved — never below one — on a refusal, at most once per `quiet`. */
  final class Concurrency(initial: Int, clock: Clock, quiet: FiniteDuration) {
    private val gate     = new tools.AdaptiveLimit(initial)
    private val halvedAt = new java.util.concurrent.atomic.AtomicReference(Option.empty[Long])
    def acquire(): Unit = gate.acquire()
    def release(): Unit = gate.release()
    def limit: Int = gate.current
    /** A read was refused: halve, unless it was halved within `quiet` (a burst of refusals is one signal) or allows one already. */
    def refused(): Unit = {
      val now  = clock.millis()
      val last = halvedAt.get
      if gate.current > 1 && last.forall(now - _ >= quiet.toMillis) && halvedAt.compareAndSet(last, Some(now)) then { gate.halve(); () }
    }
  }

  /** Spaces the reads `1 / perSecond` apart, whichever worker makes them. */
  final class Pace(perSecond: Double, clock: Clock, sleep: Long => Unit) {
    private val interval = 1000.0 / perSecond
    private val next = new tools.concurrent.AtomicState(Double.MinValue)
    def await(): Unit = {
      val wait = next.modify { slot =>
        val now = clock.millis().toDouble
        val at  = math.max(now, slot)
        (at + interval, at - now)
      }
      if wait >= 1 then sleep(wait.toLong)
    }
  }

  /** What a run did: records read, refused reads (each asked again), records given up on, the final concurrency. */
  final case class Outcome(read: Int, refusals: Int, failed: Seq[(TmdbId, String)], finalConcurrency: Int)

  /** Reads `ids` again through `read`, on `workers` threads, paced and backed off as above. */
  def readAll(ids: Seq[TmdbId], read: TmdbId => Unit, clock: Clock, sleep: Long => Unit,
              workers: Int = Workers, perSecond: Double = PerSecond, progress: Int => Unit = _ => ()): Outcome = {
    val queue       = new ConcurrentLinkedQueue[TmdbId](ids.asJava)
    val attempts    = new java.util.concurrent.ConcurrentHashMap[TmdbId, Int]()
    val concurrency = new Concurrency(workers, clock, Backoff)
    val pace        = new Pace(perSecond, clock, sleep)
    val done        = new AtomicInteger
    val refusals    = new AtomicInteger
    val failed      = new ConcurrentLinkedQueue[(TmdbId, String)]()
    def work(): Unit = {
      var next = Option(queue.poll())
      while next.isDefined do {
        val id = next.get
        concurrency.acquire()
        val refusal =
          try { pace.await(); read(id); progress(done.incrementAndGet()); false }
          catch {
            case e: HttpStatusException if Refusals(e.code) =>
              refusals.incrementAndGet(); concurrency.refused()
              if attempts.merge(id, 1, _ + _) < MaxAttempts then queue.add(id) else failed.add(id -> e.getMessage)
              true
            case NonFatal(e) => failed.add(id -> e.toString); false
          } finally concurrency.release()
        if refusal then sleep(Backoff.toMillis)
        next = Option(queue.poll())
      }
    }
    (1 to workers).map(_ => tools.DedicatedThreads.future(work())).foreach(scala.concurrent.Await.result(_, scala.concurrent.duration.Duration.Inf))
    Outcome(done.get, refusals.get, failed.asScala.toSeq.sortBy(_._1), concurrency.limit)
  }

  // ── Mongo ───────────────────────────────────────────────────────────────────────────────────

  private val Timeout = 2.minutes

  final class MongoStoredRecords(db: MongoDatabase) extends StoredRecords {
    private val Page = 5000
    def all(): Seq[RecordState] = {
      val films = db.getCollection[BsonDocument](TmdbKind.Film.collection)
      val out   = Seq.newBuilder[RecordState]
      val local = TmdbStore.Partial.Local.field
      tools.KeysetScan.scan[BsonDocument]("tmdb_films scan", tools.MongoReplies.Paging(Page, 3, 1000),
        keyOf = _.getString("_id").getValue,
        fetchPage = (after, size) => Await.result(films
          .find(Filters.and((Seq(Filters.exists(local)) ++ after.map(Filters.gt("_id", _)))*))
          .projection(Projections.include(s"$local.original_language", s"$local.credits.cast", s"$local.genres"))
          .sort(Sorts.ascending("_id")).limit(size).toFuture(), Timeout))(
        page => page.foreach(d => RecordState.of(d.getString("_id").getValue, d).foreach(out += _))) match {
        case tools.ScanOutcome.Complete            => out.result()
        case tools.ScanOutcome.Incomplete(failure) => throw failure
      }
    }
  }

  final class MongoCurrentFilms(db: MongoDatabase) extends CurrentFilms {
    private def ints(values: Seq[BsonValue]): Seq[Int] = values.collect {
      case v if v.isInt32 => v.asInt32.getValue
      case v if v.isInt64 => v.asInt64.getValue.toInt
    }
    def ids(): Set[TmdbId] = {
      val families = db.getCollection[BsonDocument]("identity_model_families")
      val named    = Seq("films", "reads.films").flatMap(field => ints(Await.result(families.distinct[BsonValue](field).toFuture(), Timeout)))
      val screened = Await.result(db.getCollection[BsonDocument]("screenings").distinct[String]("filmId").toFuture(), Timeout)
      val movies   = db.getCollection[BsonDocument]("movies")
      val tmdbIds  = screened.grouped(1000).flatMap(batch => Await.result(movies.find(Filters.in("_id", batch*))
        .projection(Projections.include("tmdbId")).toFuture(), Timeout).flatMap(d => Option(d.get("tmdbId")).toSeq)).toSeq
      ((named ++ ints(tmdbIds)).toSet).map(TmdbId(_))
    }
  }

  // ── the command ─────────────────────────────────────────────────────────────────────────────

  val commandLine: CommandLine = CommandLine("TmdbRecordBackfill",
    "Reads again from TMDB the stored film records filed without cast, original_language and genres (current ones by default).",
    CommandLine.Flag("dry-run", "count and list only; ask TMDB nothing, write nothing"),
    CommandLine.Flag("current-only", "only the records current listings and screenings read (the default)"),
    CommandLine.Flag("all", "every stale record, current or not"))
    .withPositionals(CommandLine.Positional("country", "the country code (pl, uk, de, es, us)"))

  def main(args: Array[String]): Unit = {
    val line    = commandLine.parseOrExit(args)
    val country = line.country("country").getOrElse(line.fail("<country> is required"))
    if line.flag("all") && line.flag("current-only") then line.fail("--all and --current-only exclude each other")
    val clock   = Clock.systemUTC()
    val (connection, database) = CountryDatabase.open(country)
    try run(country, database, clock, dryRun = line.flag("dry-run"), currentOnly = !line.flag("all"))
    finally connection.close()
  }

  private def run(country: Country, database: MongoDatabase, clock: Clock, dryRun: Boolean, currentOnly: Boolean): Unit = {
    val scope     = Option.when(currentOnly)(new MongoCurrentFilms(database).ids())
    val selection = select(new MongoStoredRecords(database).all(), scope)
    println(s"${country.code}: ${selection.records} records; ${selection.lackingCast} lack cast, ${selection.lackingLanguage} lack " +
      s"original_language, ${selection.lackingGenres} lack genres; ${scope.fold("every record in scope")(s => s"${s.size} current films, ${selection.inScope} of them recorded")}; " +
      s"${selection.toRead.size} to read again${if currentOnly then " (current only)" else " (all)"}")
    if dryRun then { println(s"first ids: ${selection.toRead.take(20).mkString(" ")}"); println("DRY RUN — nothing asked, nothing written."); return }
    val apiKey = _root_.settings.ProcessConfiguration.resolve().tmdbApiKey.getOrElse {
      println("TMDB_API_KEY is not set — run under `secrets run movies TMDB_API_KEY --`."); sys.exit(1)
    }
    val store  = new TmdbStore(new MongoTmdbDocuments(database), clock, feed = new services.tmdb.FiledAnswerFeed)
    val client = new HttpTmdbClient(new ReplyTap(new tools.RealHttpFetch(), new TmdbNormalizer(store, bodies = new _root_.tools.JsonBodies)), apiKey = Some(apiKey),
      language = country.language, bodies = new _root_.tools.JsonBodies)
    val total  = selection.toRead.size
    val timer  = Stopwatch.start()
    val outcome = readAll(selection.toRead, client.readRecordAgain, clock, Sleep.BlockingMillis,
      progress = n => if n % 500 == 0 then println(f"  $n / $total read, ${n / timer.seconds}%.1f req/s"))
    outcome.failed.take(20).foreach { case (id, why) => println(s"  FAILED tmdb:$id — $why") }
    println(f"${country.code}: read ${outcome.read} of $total in ${timer.seconds}%.1fs, ~${outcome.read / math.max(timer.seconds, 0.001)}%.1f req/s; " +
      s"${outcome.refusals} refused (429/503), ${outcome.failed.size} failed, concurrency ended at ${outcome.finalConcurrency}")
  }
}
