package services.identity

import models.Country
import org.bson.{BsonDocument, RawBsonDocument}

import services.titles.TitleNormalizer
import tools.OlderRefTypes.FilmIds.{RefImdbId, RefTmdbId, tmdbId}

import java.io.{DataInputStream, DataOutputStream, EOFException, FileInputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong
import scala.annotation.nowarn
import scala.jdk.CollectionConverters.*

/**
 * WHERE A WHAT-IF's ANSWERS COME FROM (`scripts/identity-what-if`), picked at [[WhatIfResolve]]'s composition root — the
 * one seam the sides differ at. Each holds the store the model and the agreement stage read and file into (`docs`, keyed
 * as production's TMDB store and `identity_family_answers` key theirs), the model's live asker (`live`, behind the
 * question memory as the worker's is: `tools.ProdLookupInputs.lookups`) and the stage's sources (`stage`,
 * [[scripts.StageAnswers]]: every question asked, filed and given up on as production's queue does it).
 *
 *  - [[offline]]: the mirror's store alone; every live ask refused, every family ask a failed attempt — a question prod
 *    never answered stays a gap (the what-if before 2026-11-05, `--offline`).
 *  - [[live]]: the mirror's store, and under it a LOCAL what-if store on disk ([[DiskTmdbDocuments]], never the mirror,
 *    never prod) holding every answer asked of the REAL services for a question the mirror lacks — TMDB, IMDb's
 *    suggestions, and the agreement's families (IMDb, Wikidata, Metacritic, Rotten Tomatoes, Filmweb where it votes),
 *    posters and catalogue pages — through the worker's own clients and parsers over production's paced wire
 *    (`HttpWiring.pacedWire`: its host policies, retries and breakers), each host at most [[HostLimit.Start]] requests at
 *    once, halved on a 429/503 ([[Throttled]]). Asked once: a repeat run reads the local store, free and deterministic.
 *    Direct requests only: no residential proxy or paid scraping service is ever asked; a host that refuses a direct
 *    request leaves its question failed, as an unreachable one.
 *
 * A recording's answers (`--recording RUN`) are `scripts.IdentityDrift.recorded` over its FakeHttp.
 */
@nowarn("msg=unused import")
object WhatIfAnswers {
  import services.identity.vocabulary.*
  import services.identity.measures.*
  // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
  // 2026-11-18, services.identityadapters since).
  import services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*
  // VoterFamily, in either package a ref keeps it: services.identity.agreement before 2026-11-20, services.identity since.
  import services.identity.agreement.*

  trait Source {
    /** The store both read and file into. */
    def docs: TmdbDocuments
    /** The model's asker for a TMDB or IMDb question the store lacks. */
    def live: IdentityLookups
    /** The agreement stage's sources. */
    def stage: scripts.StageAnswers.Sources
    /** What was asked live, by host, and at what rate; empty when nothing was. */
    def report(): String
  }

  /** The mirror's store alone, nothing asked. */
  def offline(mirror: TmdbDocuments, country: Country, clock: java.time.Clock): Source = refusing(mirror, country, clock)

  /** The mirror's store over the local what-if store under `dir` -- what earlier live runs asked -- nothing asked now:
   *  a live run's answers, replayed (`--answers cached`; the tool's fallback when TMDB's key cannot be had). */
  def cached(mirror: TmdbDocuments, dir: Path, country: Country, clock: java.time.Clock): Source =
    refusing(new Layered(new OwnFreshPosters(mirror, clock), new DiskTmdbDocuments(dir)), country, clock)

  private def refusing(held: TmdbDocuments, country: Country, clock: java.time.Clock): Source = new Source {
    val docs: TmdbDocuments = held
    val live: IdentityLookups = RefusingLookups
    val stage: scripts.StageAnswers.Sources = sources(country, Map.empty, NoFetch, _ => Nil, findIn(held, clock, _ => None))
    def report(): String = ""
  }

  /** The mirror's store over the local what-if store under `dir`, every gap asked of the real services through `wire`
   *  (production's paced wire over a real fetch, [[Throttled]]) with TMDB's key `tmdbKey`. */
  def live(mirror: TmdbDocuments, dir: Path, wire: tools.HttpFetch, tmdbKey: settings.TmdbApiKey, country: Country,
           clock: java.time.Clock, pause: Long => Unit = tools.Sleep.BlockingMillis): Source = new Source {
    private val local     = new DiskTmdbDocuments(dir)
    val docs: TmdbDocuments = new Layered(new OwnFreshPosters(mirror, clock), local)
    private val throttled = new Throttled(wire, pause = pause)
    private val bodies    = new tools.JsonBodies
    private val normalizer = new TmdbNormalizer(new TmdbStore(docs, clock, feed = new services.tmdb.FiledAnswerFeed), bodies,
      new KeptFailures(IdentityHistory.Discard, clock, "what-if"))
    // a tool file, dropped into older refs too: no per-ask counting (LiveAsks.Counted's shape differs between refs), and
    // the filing fetch by name (OlderRefs.filing)
    private val filing    = OlderRefs.filing(throttled, normalizer)
    private val tmdb      = new clients.HttpTmdbClient(filing, Some(tmdbKey), country.language, bodies)
    private val imdb      = new services.enrichment.ImdbClient(filing)
    val live: IdentityLookups = new TmdbIdentityLookups(tmdb, imdb, Nil)
    private val venueClock = new models.VenueClock(clock)
    val stage: scripts.StageAnswers.Sources = sources(country, Seq(OlderRefs.imdbFamily[FamilySource](throttled),
      new WikiFamily(new services.enrichment.WikidataClient(throttled), country.language.getLanguage),
      new FilmwebFamily(new services.enrichment.FilmwebClient(throttled),
        services.cinemas.pl.FilmwebProgrammes.resolving(throttled, () => venueClock.todayInPoland).of),
      new RottenTomatoesFamily(new services.enrichment.RottenTomatoesClient(throttled)),
      new MetacriticFamily(new services.enrichment.MetacriticClient(throttled))).map(s => s.family -> s).toMap,
      throttled, id => scala.util.Try(tmdb.posters(id, also = Seq("en"))).getOrElse(Nil),
      findIn(docs, clock, imdbId => scala.util.Try(tmdb.findByImdbId(imdbId)).toOption.map(_ => ())))
    def report(): String = throttled.report()
  }

  /** The country's agreement families ([[tools.UnmatchedClusters.familiesOf]], as every harness's stage asks them), each
   *  asked of its site in `sites`. */
  private def sources(of: Country, sites: Map[VoterFamily, FamilySource], over: tools.HttpFetch, images: RefTmdbId => Seq[clients.TmdbClient.PosterImage],
                      found: RefImdbId => Answer[Option[RefTmdbId]]): scripts.StageAnswers.Sources = new scripts.StageAnswers.Sources {
    val country: Country                            = of
    val normalizer: TitleNormalizer                 = TitleNormalizer.forCountry(of)
    val families: Seq[VoterFamily]                  = tools.UnmatchedClusters.familiesOf(of)
    val sources: Map[VoterFamily, FamilySource]     = sites.filter(site => families.contains(site._1))
    val fetch: tools.HttpFetch                      = over
    def posterImages(tmdbId: RefTmdbId): Seq[clients.TmdbClient.PosterImage] = images(tmdbId)
    def find(imdb: RefImdbId): Answer[Option[RefTmdbId]] = found(imdb)
  }

  /** An IMDb id's TMDB film as `docs` holds its find; one it does not, `ask`ed (filed into `docs` by the asking fetch)
   *  and read again. */
  private def findIn(docs: TmdbDocuments, clock: java.time.Clock, ask: RefImdbId => Option[Unit]): RefImdbId => Answer[Option[RefTmdbId]] = imdb => {
    val store = new TmdbStore(docs, clock, feed = new services.tmdb.FiledAnswerFeed)
    store.foundFirst(imdb).orElse(ask(imdb).flatMap(_ => store.foundFirst(imdb)))
      .fold[Answer[Option[RefTmdbId]]](Answer.Unknown)(Answer.Known(_))
  }

  /** No request leaves: a family, poster or catalogue ask fails, as an unreachable site's. */
  val NoFetch: tools.HttpFetch = new clients.tools.FailingHttpFetch((_, url) => new IllegalStateException(s"offline: no request is made ($url)"))

  /** `mirror`, less each film's posters (`poster|film|<tmdbId>`) THIS side's code calls out of date
   *  ([[PosterAnswerStore.fresh]]: cut at a lower cap than its own, a young film's past its re-read, too old):
   *  under [[Layered]] such a film reads the local store's document instead, and with none the stage asks again and files
   *  it there. So a change that needs answers prod has not filed (a raised poster cap) is measured on them, while a side
   *  whose code calls the mirror's document fresh (the base) reads the mirror's, never the other side's re-ask. Read only. */
  final class OwnFreshPosters(mirror: TmdbDocuments, clock: java.time.Clock) extends ForwardingTmdbDocuments(mirror) {
    private val FilmPrefix  = "poster|film|"
    private val VenuePrefix = "poster|venue|"
    private val own         = new PosterAnswerStore(new FamilyAnswerStore(mirror, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    // a venue poster too: one the mirror holds out of date (a dead link, given up on and asked again after its unread age)
    // would else shadow the fresh give-up the stage files locally, and be asked again every settle round
    override protected def withheld(kind: TmdbKind, id: String): Boolean = kind == TmdbKind.Family && (
      (id.startsWith(FilmPrefix) && id.substring(FilmPrefix.length).toIntOption.exists(film => !own.fresh(agreement.AgreementStage.PosterQuestion.Film(tmdbId(film))))) ||
      (id.startsWith(VenuePrefix) && !own.fresh(agreement.AgreementStage.PosterQuestion.Venue(id.substring(VenuePrefix.length)))))
    override def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit =
      throw new UnsupportedOperationException("the mirror is read, never written")
  }

  /** `over`'s documents first; a document it lacks read from `under`; every write to `under` alone — the mirror is
   *  read, never written. */
  final class Layered(over: TmdbDocuments, under: TmdbDocuments) extends TmdbDocuments {
    def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
      val held = over.get(kind, ids)
      held ++ under.get(kind, ids.filterNot(held.contains))
    }
    override def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
      val held = over.answers(kind, ids)
      held ++ under.answers(kind, ids.filterNot(held.contains))
    }
    def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = under.put(kind, docs)
  }

  /** `body`, asked again (up to `times`, a pause between) when a read of the mirror timed out: a mirror's `mongod` on a
   *  loaded laptop answers a batch past its 30 s now and then, and a run waited for its JVM slot for longer than that
   *  read (the parked-items review's UK run, 2026-11-05). Any other failure is the caller's. `pause`: between tries (the
   *  program's own wait, WhatIfResolve.Pause). */
  def patient[A](pause: () => Unit, times: Int = 4)(body: => A): A =
    try body
    catch {
      case e: java.util.concurrent.TimeoutException if times > 1 =>
        System.err.println(s"[what-if] a mirror read timed out ($e): asked again")
        pause()
        patient(pause, times - 1)(body)
    }

  /** `inner`'s documents, each read once and kept, a missing one too: a stage settled over a whole corpus reads its family
   *  answers one cluster at a time, and through the mirror's replay each read was a round trip (ES: 254 s of one apply).
   *  [[warm]] reads a kind's ids in batches up front; a write goes through to `inner` and is kept. */
  final class Memoised(inner: TmdbDocuments, pause: () => Unit) extends TmdbDocuments {
    private val held = TmdbKind.perKind(new ConcurrentHashMap[String, Option[BsonDocument]]())
    private def through(kind: TmdbKind, ids: Seq[String])(read: Seq[String] => Map[String, BsonDocument]): Map[String, BsonDocument] = {
      val missing = ids.distinct.filterNot(held(kind).containsKey)
      if missing.nonEmpty then {
        val found = missing.grouped(1000).flatMap(batch => patient(pause)(read(batch))).toMap
        missing.foreach(id => held(kind).putIfAbsent(id, found.get(id)))
      }
      ids.flatMap(id => Option(held(kind).get(id)).flatten.map(id -> _.clone())).toMap
    }
    def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = through(kind, ids)(inner.get(kind, _))
    def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = {
      inner.put(kind, docs)
      docs.foreach { case (id, d) => held(kind).put(id, Some(d.clone())) }
    }
    /** `ids` of `kind` read now, in batches: what a whole stage will read one by one. */
    def warm(kind: TmdbKind, ids: Seq[String]): Unit = { get(kind, ids); () }
  }

  /**
   * The local what-if store: each document's BSON bytes in memory, every write appended to `<dir>/<collection>.log` (the kind's
   * production collection) and read back on the next start — each record its id and its BSON, a later one for an id
   * replacing an earlier. A torn last record (a killed run) is dropped.
   */
  final class DiskTmdbDocuments(dir: Path) extends TmdbDocuments {
    // each document kept as its BSON bytes, read back afresh: the driver's codec alone, so a ref older than any store
    // helper of the checkout's compiles this file too
    private val codec  = new org.bson.codecs.BsonDocumentCodec
    private val appends = new tools.concurrent.SerialRunner // one batch at a time into the logs, whole
    private val memory = TmdbKind.perKind(new ConcurrentHashMap[String, Array[Byte]]())
    private def bytesOf(d: BsonDocument): Array[Byte] = {
      val buffer = new RawBsonDocument(d, codec).getByteBuffer
      val bytes  = new Array[Byte](buffer.remaining())
      buffer.get(bytes)
      bytes
    }
    Files.createDirectories(dir)
    private def fileOf(kind: TmdbKind): Path = dir.resolve(s"${kind.collection}.log")
    TmdbKind.values.foreach { kind =>
      val file = fileOf(kind)
      if Files.exists(file) then {
        val in = new DataInputStream(new java.io.BufferedInputStream(new FileInputStream(file.toFile)))
        try {
          var more = true
          while more do {
            try {
              val idLength = in.readInt()
              val id       = new String(in.readNBytes(idLength), StandardCharsets.UTF_8)
              val length   = in.readInt()
              val bytes    = in.readNBytes(length)
              if id.getBytes(StandardCharsets.UTF_8).length != idLength || bytes.length != length then more = false
              else memory(kind).put(id, bytes)
            } catch { case _: EOFException => more = false }
          }
        } finally in.close()
      }
    }
    private val logs = new ConcurrentHashMap[TmdbKind, java.nio.channels.FileChannel]()
    private def logOf(kind: TmdbKind) = logs.computeIfAbsent(kind, k => java.nio.channels.FileChannel.open(fileOf(k),
      java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.WRITE, java.nio.file.StandardOpenOption.APPEND))
    def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] =
      ids.flatMap(id => Option(memory(kind).get(id)).map(bytes => id -> new RawBsonDocument(bytes).decode(codec))).toMap
    /** Kept, and appended to the kind's log as ONE write: another what-if appending to the same store at once (two
     *  agents, one country) interleaves whole batches, never parts of a record. */
    def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = if docs.nonEmpty then {
      val batch = new java.io.ByteArrayOutputStream()
      val out   = new DataOutputStream(batch)
      docs.foreach { case (id, d) =>
        val bytes   = bytesOf(d)
        val idBytes = id.getBytes(StandardCharsets.UTF_8)
        memory(kind).put(id, bytes)
        out.writeInt(idBytes.length); out.write(idBytes); out.writeInt(bytes.length); out.write(bytes)
      }
      out.flush()
      val channel = logOf(kind)
      appends.run {
        val bytes = java.nio.ByteBuffer.wrap(batch.toByteArray)
        while bytes.hasRemaining do channel.write(bytes)
      }
    }
    def size(kind: TmdbKind): Int = memory(kind).size
  }

  /** How many requests one host is asked at once: [[Start]], halved on every 429 or 503 it answers, never below 1. */
  /** How many requests one host is asked at once to start with; a 429 or 503 halves it, never below 1. */
  object HostLimit { val Start = 8 }

  /** WHEN A FAILED LIVE ASK IS ASKED AGAIN (pure). A connect timeout, or a skip by an open circuit breaker, says the host
   *  was briefly unreachable, not that it refused: the ask is made again after the breaker's cool-down, so a short outage
   *  is not charged to the failed-asks budget (2026-12-08/09: 29/367, 77/343 and 34/34 failed, a circuit-open skip
   *  counted as one each). Any other failure is final. An ask that still fails after its retries IS failed: a question
   *  with no answer never passes silently, and a persistent outage still exhausts the budget. */
  object AskRetry {
    /** Asks again after a failure: the second covers a half-open trial another ask claimed first. */
    val Retries = 2
    /** The breaker's own cool-down (`HostCircuitBreakerHttpFetch.openDuration`), waited after a connect timeout. */
    val ConnectCoolDownMillis = 60_000L
    /** A breaker open longer than this is an outage, not a blip: not waited out. */
    val LongestWaitMillis = 150_000L
    /** Slack past the breaker's `openForMs`, so the retry meets it half-open. */
    val Slack = 1_000L

    /** The milliseconds to wait before asking again after `failure`, `left` retries remaining; none when it is final. */
    def waitFor(failure: Throwable, left: Int): Option[Long] =
      if left <= 0 then None
      else causes(failure).collectFirst {
        case open: tools.CircuitOpenException => open.openForMs + Slack
        case _ if connectTimeout(failure)      => ConnectCoolDownMillis
      }.filter(_ <= LongestWaitMillis)

    private def causes(e: Throwable): Seq[Throwable] =
      Iterator.iterate(e)(_.getCause).takeWhile(_ != null).take(8).toSeq

    private def connectTimeout(e: Throwable): Boolean = causes(e).exists {
      case _: java.net.http.HttpConnectTimeoutException => true
      case _: java.net.ConnectException                 => false
      case t => Option(t.getMessage).exists(_.toLowerCase(java.util.Locale.ROOT).contains("connect timed out"))
    }
  }

  /** `inner`, each host behind its own [[tools.AdaptiveLimit]], and every request counted by host for the throughput line.
   *  A request that failed on a connect timeout or an open circuit is asked again after the cool-down ([[AskRetry]]),
   *  `pause` (milliseconds) waited with no slot held; the ask counts as failed only when its last try did. */
  final class Throttled(inner: tools.HttpFetch, start: Int = HostLimit.Start,
                        pause: Long => Unit = tools.Sleep.BlockingMillis) extends tools.ForwardingHttpFetch {
    private val limits   = new ConcurrentHashMap[String, tools.AdaptiveLimit]()
    private val asked    = new ConcurrentHashMap[String, AtomicLong]()
    private val failed   = new ConcurrentHashMap[String, AtomicLong]()
    private val retried  = new AtomicLong
    private val halvings = new AtomicLong
    private val started  = System.nanoTime()
    private def hostOf(url: String) = scala.util.Try(java.net.URI.create(url).getHost).toOption.flatMap(Option(_)).getOrElse("?")
    protected def next(url: String): tools.HttpFetch = inner
    protected def around[T](url: String)(call: tools.HttpFetch => T): T = {
      val host = hostOf(url)
      asked.computeIfAbsent(host, _ => new AtomicLong).incrementAndGet()
      asking(host, url, AskRetry.Retries)(call)
    }
    private def asking[T](host: String, url: String, left: Int)(call: tools.HttpFetch => T): T =
      try once(host)(call)
      catch {
        case scala.util.control.NonFatal(e) =>
          AskRetry.waitFor(e, left) match {
            case Some(millis) =>
              retried.incrementAndGet()
              System.err.println(s"[what-if] $host unreachable (${e.getMessage}): asked again in ${millis / 1000}s")
              pause(millis)
              asking(host, url, left - 1)(call)
            case None =>
              failed.computeIfAbsent(host, _ => new AtomicLong).incrementAndGet()
              System.err.println(s"[what-if] failed $host $url ${e.getClass.getSimpleName}: ${e.getMessage}") // the side's run.log names what failed
              throw e
          }
      }
    private def once[T](host: String)(call: tools.HttpFetch => T): T = {
      val limit = limits.computeIfAbsent(host, _ => new tools.AdaptiveLimit(start))
      limit.acquire()
      try call(inner)
      catch {
        case e: tools.HttpStatusException if e.code == 429 || e.code == 503 =>
          val now = limit.halve(); halvings.incrementAndGet()
          System.err.println(s"[what-if] $host answered ${e.code}: at most $now request(s) at once from now on")
          throw e
      } finally limit.release()
    }
    def requests: Long = asked.values.asScala.map(_.get).sum
    /** `N requests (host n, ...; f failed) in Ts, ~r req/s[, k halvings]`, or empty when nothing was asked. */
    def report(): String = if requests == 0 then "" else {
      val seconds = math.max((System.nanoTime() - started) / 1e9, 0.001)
      val byHost  = asked.asScala.toSeq.sortBy(-_._2.get).map { case (h, n) => s"$h ${n.get}" }.mkString(", ")
      val fails   = failed.values.asScala.map(_.get).sum
      f"$requests live request(s) ($byHost; $fails failed) in $seconds%.0fs, ~${requests / seconds}%.1f req/s" +
        (if halvings.get > 0 then s", concurrency halved ${halvings.get} time(s)" else "") +
        (if retried.get > 0 then s", ${retried.get} asked again after an outage" else "")
    }
  }
}
