package services.identity

import models.{StoredMovieRecord, StringPool, TmdbId}

import tools.SpecClock.given

import models.{Cinema, CinemaMovie, Country, Movie, Showtime, UsCinema, ListingKey}
import services.movies.{CinemaSlotBuilder, ScreeningTokens, SingleCountryNormalizer}
import java.time.LocalDateTime
import services.identity.measures.{Listing, Resolution, ResolverDecision}

/** A steady identity-projection draft at worker-us's size (~100k listings, ~2.1k films, a skewed
 *  venue spread), timed and allocation-counted per tick: run with
 *  `sbt "identity/Test/runMain services.identity.IdentityDraftBench"`. Not a spec — a measuring tool. */
object IdentityDraftBench {
  private val SpecYear = tools.SpecClock.latestTitleYear.value
  // `sbt "identity/Test/runMain services.identity.IdentityDraftBench 8 300 <dir> [adopt]"` projects 8 ticks, re-reading 300 venues
  // a tick, scopes after the first as production does, and writes class histograms of the state kept between ticks to
  // <dir> (optional); a trailing `whole` projects the whole corpus every tick. `shifts=N` moves N rows a tick (200);
  // `churn=N` runs N young collections of garbage after each tick, as the ~2 minutes between two of worker-us's light
  // projections do, and prints what each tick left promoted to the old generation — run it with production's collector
  // and heap (`-XX:+UseSerialGC -Xms1152m -Xmx1152m`).
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val slots      = new CinemaSlotBuilder(Country.Poland.language, new StringPool)
  private val tokens     = ScreeningTokens.of(Country.Poland)
  private val start      = LocalDateTime.of(2026, 10, 4, 12, 0)

  /** The bench's arguments: `[ticks] [rereads] [<dir>|-]`, the words `adopt` `decoded` `whole`, and `shifts=N` `churn=N`
   *  anywhere. (The identity module sits below testkit, so this reads them itself, as strictly as `tools.CommandLine`.) */
  final case class Options(ticks: Int = 6, rereads: Int = 300, histograms: Option[java.nio.file.Path] = None, adopt: Boolean = false,
                           decoded: Boolean = false, whole: Boolean = false, shifts: Int = 200, churn: Option[Int] = None)

  private val Words = Set("adopt", "decoded", "whole")

  /** The options, or why not: a number that is none, a `name=N` or a fourth bare argument it does not know, or a
   *  histogram directory that does not exist — each of which the old `args.lift`/`contains` reading ran past (a
   *  mistyped `adpot` became the histogram directory, a non-numeric re-read count the default). */
  def parse(args: Seq[String]): Either[String, Options] = {
    def number(name: String, value: String) = value.toIntOption.filter(_ >= 0).toRight(s"$name wants a whole number, got $value")
    val (named, rest)  = args.partition(_.contains("="))
    val (words, bare)  = rest.partition(Words)
    val start = Right(Options(adopt = words.contains("adopt"), decoded = words.contains("decoded"), whole = words.contains("whole"))): Either[String, Options]
    val withNamed = named.foldLeft(start) {
      case (o, s"shifts=$n") => o.flatMap(opts => number("shifts", n).map(v => opts.copy(shifts = v)))
      case (o, s"churn=$n")  => o.flatMap(opts => number("churn", n).map(v => opts.copy(churn = Some(v))))
      case (_, other)        => Left(s"unknown option $other (shifts=N, churn=N)")
    }
    withNamed.flatMap { o =>
      bare match {
        case Seq(_, _, _, extra, _*) => Left(s"unexpected argument $extra (words: ${Words.toSeq.sorted.mkString(", ")})")
        case _ => for
          ticks   <- bare.lift(0).fold(Right(o.ticks): Either[String, Int])(number("ticks", _))
          rereads <- bare.lift(1).fold(Right(o.rereads): Either[String, Int])(number("rereads", _))
          dir     <- bare.lift(2).filterNot(_ == "-").map(java.nio.file.Paths.get(_)).fold(Right(None): Either[String, Option[java.nio.file.Path]])(d =>
                       if java.nio.file.Files.isDirectory(d) then Right(Some(d)) else Left(s"no directory $d for the histograms"))
        yield o.copy(ticks = ticks, rereads = rereads, histograms = dir)
      }
    }
  }

  def main(args: Array[String]): Unit = {
    val options = parse(args.toSeq).fold(why => { System.err.println(s"IdentityDraftBench: $why"); sys.exit(2) }, identity)
    val run     = new Run(options)
    run.describe()
    (1 to options.ticks).foreach(run.tick)
    if options.churn.isDefined then run.heapNow("afterTicks")
    run.retainedHeap()
  }

  private def timed[A](body: => A): (A, Double, Double) = {
    val (stopwatch, allocated) = tools.ThreadAllocation.of(tools.Stopwatch.timed(body))
    (stopwatch.value, stopwatch.seconds, allocated / 1e6)
  }

  /** One run: the synthetic corpus, the state the worker keeps between projections, and the steps that tick it. The kept
   *  pieces are fields so that [[retainedHeap]] lets go of them one at a time and reads what each held. */
  private final class Run(options: Options) {
    private val venueCount = 2500
    private val filmCount  = 2150
    private val venues     = (0 until venueCount).map(v => new UsCinema(s"Venue $v Theatre", s"Venue $v"): Cinema)
    private val rng        = new scala.util.Random(7)
    private def cm(cinema: Cinema, film: Int, shift: Int): CinemaMovie =
      CinemaMovie(Movie(s"Film Number $film", releaseYear = Some(2000 + film % 26)), cinema, None, Some(s"https://v/${film}"), None, Nil, Nil,
        (0 until 14).map(h => Showtime(start.plusHours((h * 11 + shift).toLong), None)))
    private val placement: Seq[(Int, Cinema)] = (0 until filmCount).flatMap { f =>
      val n = math.min(venueCount, math.max(1, 13000 / (f + 1)))
      rng.shuffle(venues).take(n).map(f -> _)
    }
    // As production: the archive's rows (each a scrape's own objects), the identity model's listings (read from its store,
    // so its own objects and keys), and the intake's per venue, projected anew from a scrape's rows each time a venue is
    // read again — with the model's object for a listing it holds the same when `adopt` is given.
    private val shift = scala.collection.mutable.HashMap.empty[(Int, Cinema), Int]
    private var rows: Map[(Int, Cinema), CinemaMovie] = placement.map { case (f, c) => shift((f, c)) = 0; (f, c) -> cm(c, f, 0) }.toMap
    private var modelled = rows.map { case ((f, c), _) => val l = Listing.of(c, cm(c, f, shift((f, c))), normalizer); l.key -> l }
    private def scraped(c: Cinema): Seq[ProjectedListing] = rows.toSeq.collect { case ((f, cc), _) if cc eq c =>
      val row = cm(c, f, shift((f, c)))
      rows += (f, c) -> row
      val fresh = Listing.of(c, row, normalizer)
      ProjectedListing.of(if options.adopt then modelled.get(fresh.key).filter(_ == fresh).getOrElse(fresh) else fresh, row)
    }
    private val rowsOf: Set[Cinema] => Map[Cinema, Seq[CinemaMovie]] = vs => rows.toSeq.collect { case ((_, c), row) if vs(c) => c -> row }.groupMap(_._1)(_._2)
    private val slotSource = new VenueSlots.FromArchive(normalizer, slots, tokens, rowsOf)
    private var families   = modelFamilies()
    private var resolution = { val decisions = families.flatMap(_.decisions).sortBy(_.members.head)(using ListingKey.ordering)
      Resolution(decisions, decisions.size, decisions.zipWithIndex.flatMap { case (d, i) => d.members.map(_ -> i) }.toMap,
        Nil, Nil, 0, 0, 0, 0, 0, Map.empty) }

    private var memo     = new VenueSlotMemo(0L)
    private var stored   = Map.empty[models.FilmId, StoredMovieRecord]
    private var counters = FilmIdCounters.empty
    private var live     = new LiveProjectionIndex(normalizer)
    private var shapes   = FilmShapes()
    private var lastOk   = false
    // As the intake: a venue's listing is the same object until the venue is read again — and, as production scrapes
    // every venue on a cadence, `rereads` venues a tick are read again into new objects whether or not they moved.
    private var venueSeqs = Map.empty[String, Seq[ProjectedListing]]
    private var moved     = venues.toSet
    import scala.jdk.CollectionConverters.*
    private val beans   = java.lang.management.ManagementFactory.getGarbageCollectorMXBeans.asScala.filter(_.getName == "Copy")
    private val tenured = java.lang.management.ManagementFactory.getMemoryPoolMXBeans.asScala.find(_.getName == "Tenured Gen").orNull
    private var tenuredBefore = Option(tenured).fold(0L)(_.getUsage.getUsed)
    // Written, never read: the allocations escape into it, so the JIT cannot elide them and young collections happen.
    @scala.annotation.unused private var sink: Array[Byte] = null

    /** As the identity model holds them after a restart: each film's family decoded from its store (keys and node texts
     *  of their own), then — unless `decoded` is given, as before 2026-10-05 — named by the held listings' key objects
     *  and the corpus's node texts (`RegionFamily.sharing`, what `IncrementalResolver.remember` does). */
    private def modelFamilies() = {
      val corpusText = modelled.map { case (key, listing) => key -> listing.rawTitle }
      modelled.values.toSeq.groupBy(_.rawTitle).toSeq.sortBy(_._1).zipWithIndex.map { case ((title, ls), i) =>
        val keys     = ls.map(_.key)
        val decision = ResolverDecision(keys.sorted, Some(TmdbId(i + 1)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
        val family   = IdentityResolver.RegionFamily(keys.toSet, Seq(decision), Set(s"t:$title"), Set.empty, Set(TmdbId(i + 1)),
          CorpusContext.Reads(Set(title), Set.empty, Set.empty, Set.empty, Set(TmdbId(i + 1)), Set.empty), keys.map(k => k -> new String(title)).toMap)
        val decoded  = MongoIdentityModelStore.decode(new org.bson.RawBsonDocument(  // as read off the wire: every string anew
          MongoIdentityModelStore.encode(StoredFamily(StoredFamily.idOf(keys), family, 0L)), new org.bson.codecs.BsonDocumentCodec)).family
        if options.decoded then decoded
        else decoded.sharing(k => modelled.get(k).fold(k)(_.key), (k, text) => corpusText.get(k).filter(_ == text).getOrElse(text))
      }
    }

    def describe(): Unit =
      println(s"${rows.size} listings, ${resolution.decisions.size} films, ${(0 until filmCount).map(f => normalizer.sanitize(s"Film Number $f")).distinct.size} distinct slot titles")

    private def byVenue(): Seq[(String, Seq[ProjectedListing])] = {
      val reread = rng.shuffle(venues).take(options.rereads).toSet
      venues.foreach(c => if moved(c) || reread(c) then { val ls = scraped(c); if ls.nonEmpty then venueSeqs += c.displayName -> ls })
      moved = Set.empty
      venueSeqs.toSeq
    }

    /** One projection: the intake's read, the scope, the draft, the plan, the writes, each timed and allocation-counted. */
    def tick(tick: Int): Unit = {
      if tick > 2 then shiftRows(tick)
      val held = modelled.keys
      val ((index, changes), indexS, indexMB) = timed {
        val changes = live.update(byVenue(), held, resolution.decisions, stored.values.toSeq, SpecYear)
        (live.index(counters), changes)
      }
      val (scope, scopeS, scopeMB) = timed(if !lastOk || options.whole then ProjectionScope.Whole else
        ProjectionScope.close(index, changes ++ ProjectionScope.standing(index)))
      val (undetailed, draftS, draftMB) = timed(IdentityProjectionPlan.draftOf(index, scope, normalizer, slotSource, memo,
        shapes, changes.listings))
      val draft  = withDetails(undetailed)
      val counts = memo.endTick(scope)
      val ((plan, changed), restS, restMB) = timed(finished(draft, index))
      val size = if scope.whole then "whole" else s"${scope.films.size} films/${scope.listings.size} listings"
      println(f"tick $tick ($size): index ${indexS}%.2fs ${indexMB}%.0fMB, scope ${scopeS}%.2fs ${scopeMB}%.0fMB, " +
        f"draft ${draftS}%.2fs ${draftMB}%.0fMB, finish+compare ${restS}%.2fs ${restMB}%.0fMB; total ${indexS + scopeS + draftS + restS}%.2fs " +
        f"${indexMB + scopeMB + draftMB + restMB}%.0fMB; changed ${changed.size}; slots reused ${counts._1}, built ${counts._2} ${memo.lastMisses()}")
      store(plan, changed)
      counters = counters.appended(plan.counterAdditions).toOption.get
      val (_, writtenS, writtenMB) = timed(live.written(changed, plan.retired, SpecYear))
      println(f"  written ${writtenS}%.3fs ${writtenMB}%.0fMB")
      shapes.commit(scope)
      lastOk   = true
      options.churn.foreach(churn(tick, _))
    }

    /** `options.shifts` rows move a tick from the third on: their listings are new objects the model holds. */
    private def shiftRows(tick: Int): Unit =
      rng.shuffle(rows.keys.toSeq).take(options.shifts).foreach { k =>
        shift(k) = tick; moved += k._2
        val l = Listing.of(k._2, cm(k._2, k._1, tick), normalizer)
        modelled += l.key -> l
      }

    /** As the projection's details fetch: a film new to its record gets TMDB's details, once. */
    private def withDetails(draft: ProjectionDraft): ProjectionDraft =
      draft.copy(drafts = draft.drafts.map(d => d.needsDetails.fold(d)(film =>
        d.copy(record = d.record.copy(data = d.record.data + (models.Tmdb -> models.SourceData(title = Some(s"Film $film"))))))))

    private def finished(draft: ProjectionDraft, index: ProjectionIndex): (ProjectionPlan, Seq[ProjectedFilm]) = {
      val plan = FilmKeys.finish(draft, normalizer, stored.contains)
      // As ProjectionWrite: only the films that differ from the stored (lean) records are completed.
      val changed = FullVenueSlots.complete(plan.films.filter(f => stored.get(f.id).forall(s =>
        s.key(normalizer) != f.key || !models.ShowtimesDigest.leanEqual(f.record, s.record))), draft, id => stored.get(id).map(_.record), index, slotSource)
      (plan, changed)
    }

    /** As the writes: only the changed films are stored again, every other keeps its record as it was.
     *  As the cache keeps them: a slot it holds already stays the object held, every other is stripped (`forCacheOver`). */
    private def store(plan: ProjectionPlan, changed: Seq[ProjectedFilm]): Unit =
      stored = stored -- plan.retired ++ changed.map { f =>
        val held = stored.get(f.id).fold(Map.empty[models.Source, models.SourceData])(_.record.data)
        val data = f.record.data.foldLeft(f.record.data) { case (data, (source, slot)) =>
          if held.get(source).exists(_ eq slot) then data else data.updated(source, models.ShowtimesDigest.stripSlot(slot)) }
        f.id -> StoredMovieRecord(f.title, f.year, f.record.copy(data = data), f.id, Some(f.key))
      }

    private def youngCollections(): Long = beans.map(_.getCollectionCount).sum

    /** Garbage after the tick, as the ~2 minutes between two light projections: `gcs` young collections, and what the tick
     *  left promoted to the old generation. */
    private def churn(tick: Int, gcs: Int): Unit = {
      val until = youngCollections() + gcs
      while youngCollections() < until do sink = new Array[Byte](4096)
      val now = tenured.getUsage.getUsed
      println(f"  promoted ${(now - tenuredBefore) / 1e6}%.1f MB")
      tenuredBefore = now
      if tick == 3 then heapNow("afterTick3")
    }

    // The heap, unreachable objects included, before any collection: what the ticks since the last full collection
    // promoted and left to die in the old generation is the difference of two of these, by class.
    def heapNow(name: String): Unit = options.histograms.foreach { dir =>
      new ProcessBuilder("jcmd", ProcessHandle.current.pid.toString, "GC.class_histogram", "-all")
        .redirectOutput(new java.io.File(s"$dir/$name.txt")).start().waitFor(); ()
    }

    private def histogram(name: String): Unit = options.histograms.foreach { dir =>
      val out = new ProcessBuilder("jcmd", ProcessHandle.current.pid.toString, "GC.class_histogram").redirectOutput(new java.io.File(s"$dir/$name.txt")).start()
      out.waitFor(); ()
    }

    // Retained heap: what each piece of kept state holds beyond the listings, rows and stored records the
    // worker keeps anyway (those stay reachable below). Each piece is let go of in turn and the heap read after a full collection.
    def retainedHeap(): Unit = {
      def used(): Long = { (1 to 4).foreach { _ => System.gc(); Thread.sleep(200) }; val r = Runtime.getRuntime; r.totalMemory - r.freeMemory }
      val all = used()
      histogram("all")
      shapes = null; val noShapes = used()
      histogram("noShapes")
      live = null; val noLive = used()
      histogram("noLive")
      memo = null; val noMemo = used()
      histogram("noMemo")
      families = null; resolution = null; val noModel = used()
      histogram("noModel")
      println(f"retained: FilmShapes ${(all - noShapes) / 1e6}%.0fMB, LiveProjectionIndex ${(noShapes - noLive) / 1e6}%.0fMB, " +
        f"VenueSlotMemo ${(noLive - noMemo) / 1e6}%.0fMB, model families+resolution ${(noMemo - noModel) / 1e6}%.0fMB; " +
        f"total ${all / 1e6}%.0fMB, still live ${noModel / 1e6}%.0fMB (${stored.size} stored, ${venueSeqs.size} venues, ${rows.size} rows)")
    }
  }
}
