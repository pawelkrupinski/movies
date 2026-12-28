package services.identity

import models.Country
import org.bson.BsonDocument
import org.mongodb.scala.{MongoClient, MongoDatabase, ObservableFuture}
import models.ListingKey
import services.titles.TitleNormalizer

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.{Clock, Instant}
import scala.concurrent.Await
import scala.annotation.nowarn
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/**
 * ONE SIDE OF A WHAT-IF (`scripts/identity-what-if`): this checkout's model over the LOCAL prod mirror's corpus as its
 * history held it at `--at` (`mongodb://127.0.0.1:28017`, read-only; listings, venue pages and the TMDB store replayed by
 * [[IdentityHistoryReplay]]), so a base and a head built from two refs resolve the very same snapshot.
 *
 *  - BASE (no `--select`): every family, resolved against the corpus's context ([[IdentityResolver.resolveRegion]]).
 *    Writes `takes.tsv` (each listing's family, take and the rule ids that decided it: [[DecisionTrace.rulesOf]] and the
 *    stage's), `families.tsv` (each family's block keys) and `prod.tsv` (prod's served take, as the mirror holds it now).
 *  - HEAD (`--select FILE --families FILE`): only the base families the change can reach (the script's selection by
 *    rule ids, every listing key a line), re-resolved by this code against the corpus's context — group by group on
 *    `--threads`, widened ([[affected]]) while a re-resolved family carries a block key of another group or of a base
 *    family outside. Writes `takes.tsv` for the listings re-resolved, and `region.tsv` (how it widened). `--whole` also
 *    resolves every family (`takes-whole.tsv`): what `--verify` checks the selection against.
 *
 * Keys are [[ListingKey.serialised]] with its NULs as U+001E; a list field's items are U+001F-separated.
 *
 *   worker/Test/runMain services.identity.WhatIfResolve <cc> --at ISO --out DIR [--select FILE --families FILE [--whole]] [--threads 6]
 *
 * Self-contained on purpose: the script drops this file (and tools/MemoLookups.scala) into a ref from before it.
 */
@nowarn("msg=unused import")
object WhatIfResolve {
  // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
  // 2026-11-18, services.identityadapters since).
  import services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*
  // Listing and the decision values, in either package a ref keeps them: services.identity before 2026-11-20 (lane P7),
  // services.identity.measures since.
  import services.identity.measures.*


  /** A base family as `families.tsv` and `takes.tsv` hold it: its members' keys and the keys it blocks under. */
  final case class Family(id: String, members: Set[String], blockKeys: Set[String])

  /** One family of a re-resolve: its members' keys and its block keys. */
  final case class Resolved(members: Set[String], blockKeys: Set[String])

  /** How a selection widened: the groups re-resolved last, each group's families, and the rounds it took. */
  final case class Region(groups: Seq[Set[String]], resolved: Seq[Seq[Resolved]], rounds: Int) {
    def listings: Set[String] = groups.flatten.toSet
  }

  /**
   * The re-resolve of `selected` (keys of whole base families): each base family holding one is a group, every group
   * resolved on its own (`resolve`, many at once); then groups whose families share a block key are merged, and a base
   * family outside whose block key a group's family carries is joined to it — the families a whole resolve would have
   * merged — and only the groups that changed are resolved again, until none does.
   */
  def affected(selected: Set[String], base: Seq[Family], resolve: Seq[Set[String]] => Seq[Seq[Resolved]]): Region = {
    val familyOf  = base.flatMap(f => f.members.map(_ -> f)).toMap
    val byKey     = base.flatMap(f => f.blockKeys.map(_ -> f)).groupMap(_._1)(_._2)
    var groups    = selected.toSeq.flatMap(familyOf.get).distinct.map(_.members) ++
      (selected -- familyOf.keySet).toSeq.sorted.map(Set(_))
    var results   = Map.empty[Set[String], Seq[Resolved]]
    var rounds    = 0
    var changed   = true
    while changed do {
      rounds += 1
      val fresh = groups.filterNot(results.contains)
      results = results.filter(r => groups.contains(r._1)) ++ fresh.zip(resolve(fresh))
      // a group's block keys reach other groups and base families: merge everything reachable, transitively
      val keysOf  = groups.map(g => g -> results(g).flatMap(_.blockKeys).toSet).toMap
      val holders = groups.flatMap(g => keysOf(g).map(_ -> g)).groupMap(_._1)(_._2)
      val merged  = scala.collection.mutable.ArrayBuffer.empty[Set[String]]
      val seen    = scala.collection.mutable.Set.empty[Set[String]]
      groups.foreach { start =>
        if !seen(start) then {
          var members = Set.empty[String]
          val queue   = scala.collection.mutable.Queue(start)
          seen += start
          while queue.nonEmpty do {
            val g = queue.dequeue()
            members ++= g
            keysOf(g).foreach { key =>
              holders.getOrElse(key, Nil).filterNot(seen).foreach { other => seen += other; queue.enqueue(other) }
              byKey.getOrElse(key, Nil).foreach(f => members ++= f.members)
            }
          }
          merged += members
        }
      }
      changed = merged.toSet != groups.toSet
      groups  = merged.toSeq
    }
    Region(groups, groups.map(results), rounds)
  }

  final case class Corpus(listings: Seq[Listing], lookups: IdentityLookups, answers: WhatIfAnswers.Source, clock: Clock)

  /** Between two tries of a mirror read that timed out ([[WhatIfAnswers.patient]]). */
  val Pause: () => Unit = () => Thread.sleep(2000)

  /** The ids of every family answer `db` holds. */
  def familyAnswerIds(db: MongoDatabase, within: FiniteDuration): Seq[String] =
    Await.result(db.getCollection[BsonDocument](TmdbKind.Family.collection).find()
      .projection(new BsonDocument("_id", new org.bson.BsonInt32(1))).batchSize(tools.MongoReplies.Default).toFuture(), within)
      .map(_.getString("_id").getValue)

  /** The country's corpus as the mirror's history held it at `at`: listings, venue pages and TMDB documents; a question
   *  the mirror's store lacks answered by `answering` (the composition root's pick: [[WhatIfAnswers.offline]] refuses,
   *  [[WhatIfAnswers.live]] asks the real services and files into the local what-if store). */
  def corpusAt(db: MongoDatabase, country: Country, at: Instant, normalizer: TitleNormalizer,
               answering: TmdbDocuments => WhatIfAnswers.Source): Corpus = {
    val world    = MirrorWorld.at(db, country, at, normalizer)
    // the mirror's store as it stood at `at`, each document read once: its family answers all read up front, in batches
    val mirror   = new WhatIfAnswers.Memoised(world.documents, Pause)
    mirror.warm(TmdbKind.Family, WhatIfAnswers.patient(Pause)(familyAnswerIds(db, 5.minutes)))
    val answers  = answering(mirror)
    // the world's clock: the moment replayed, never the wall's (MirrorWorld)
    val lookups  = tools.ProdLookupInputs.lookups(answers.docs, world.pages, tools.ProdLookupInputs.enrichersOf(country, world.clock), answers.live,
      country, world.clock)
    Corpus(world.listings, new tools.MemoLookups(lookups), answers, world.clock)
  }

  /** The FINAL take of `decisions` (the model's, over `listings`): a fresh, unbudgeted agreement stage applied and asked
   *  to its fixpoint ([[scripts.StageAnswers.settle]]) -- what a worker with nothing kept serves, as the CI gate's whole
   *  resolve settles it (`scripts.IdentityDrift.whole`) -- its answers the corpus's ([[Corpus.answers]]). */
  def settled(decisions: Seq[ResolverDecision], listings: Seq[Listing], corpus: Corpus, applies: TakeFlips = new TakeFlips): Resolution = {
    val moment  = new tools.MutableClock(corpus.clock.instant())
    val answers = new scripts.StageAnswers(corpus.answers.stage, corpus.answers.docs, moment, _ => None)
    val stage   = answers.stage(corpus.lookups, new services.identity.agreement.InMemoryAgreementVerdicts, budgets = false)
    val byKey   = listings.map(l => l.key -> l).toMap
    val model   = tools.UnmatchedClusters.resolutionOf(decisions.filter(_.members.exists(byKey.contains)))
    // THE TRANSIENT: each apply's served films, the cold start a worker booting with nothing kept serves while it settles
    def apply(): Resolution = {
      val now = stage.apply(model, byKey.get, answers.store.version)
      applies.record(s"apply ${applies.recorded + 1}", served(now), _ => false)
      now
    }
    scripts.StageAnswers.settle(stage, () => apply(), answers, moment, _ => false, log = true)
  }

  /** Each listing's served film in `resolution`, as the drift harness records it ([[scripts.IdentitySlice.filmOf]]). */
  def served(resolution: Resolution): Iterator[(ListingKey, TakeFlips.Served)] =
    resolution.decisions.iterator.flatMap(d => d.members.iterator.map(_ -> TakeFlips.Served(scripts.IdentitySlice.filmOf(d), d.basis.toString)))

  /** THE TRANSIENT's files (scripts/identity_what_if_transient.py judges them): `transient.tsv`, each apply's listings
   *  served no film where the settled take has one ([[TakeFlips.servedNone]]); `unsteady.tsv`, each listing whose served
   *  film changed more than once on the way ([[TakeFlips.unsteady]]: every apply is answers alone). */
  def transientRows(applies: TakeFlips, settledTakes: Resolution, keys: Iterable[ListingKey]): (Seq[Seq[String]], Seq[Seq[String]]) = {
    val finalTake = served(settledTakes).map { case (key, s) => key -> s.film }.toMap.withDefaultValue(TakeFlips.NoFilm)
    val none      = applies.servedNone(keys, finalTake).zipWithIndex.map { case (n, i) => Seq((i + 1).toString, n.toString) }
    val unsteady  = applies.unsteady(_ => true).map(u => Seq(keyOf(u.key), clean(u.films), clean(u.line)))
    (none, unsteady)
  }

  /** A decision's take as the files hold it: its film, `none`, or `None` while Pending -- PopulationMonotonicity.takeOf's,
   *  restated over [[TakeOutcome]] alone: this file is dropped into refs from before that helper (2026-11-01's). */
  private def takeOf(decision: ResolverDecision): Option[String] = decision.outcome match {
    case TakeOutcome.Pending(_)  => None
    case TakeOutcome.Taken(film) => Some(film)
    case TakeOutcome.NoFilm(_)   => Some("none")
  }

  /** Each listing's row of `final.tsv`: key, final take (`pending` while the stage waits), its basis. */
  private def finalRows(settledTakes: Resolution, keys: Iterable[ListingKey]): Seq[Seq[String]] = {
    val decided = settledTakes.decisions.flatMap(d => d.members.map(_ -> d)).toMap
    keys.toSeq.sortBy(keyOf).map { key =>
      val decision = decided.get(key)
      Seq(keyOf(key), decision.flatMap(takeOf).getOrElse("pending"), decision.fold("-")(d => clean(d.basis.toString)))
    }
  }

  /** The keys a selection file lists, one a line, each WHOLE: a key may end in its separator (a page-less listing
   *  with no year or director), which a trim would cut off. */
  def selection(lines: Seq[String]): Set[String] = lines.filter(_.nonEmpty).toSet

  /** A listing's key as the files hold it: [[ListingKey.serialised]], its NULs as U+001E and a line break or tab a raw
   *  title carries escaped ("„Skrzypek na dachu”\nMusical wszech czasów…"), so a key is one field of one line. */
  def keyOf(key: ListingKey): String =
    ListingKey.serialised(key).replace('\u0000', '\u001e').replace("\\", "\\\\").replace("\n", "\\n").replace("\r", "\\r").replace("\t", "\\t")
  private def clean(text: String): String = text.replaceAll("[\t\r\n]", " ")
  private def list(items: Iterable[String]): String = items.toSeq.sorted.map(clean).mkString("\u001f")
  private def items(field: String): Set[String] = if field.isEmpty then Set.empty else field.split('\u001f').toSet
  private def tsv(path: Path, header: String, rows: Iterable[Seq[String]]): Unit =
    Files.writeString(path, (header +: rows.map(_.mkString("\t")).toSeq).mkString("", "\n", "\n"), StandardCharsets.UTF_8)

  /** Each listing's row of `takes.tsv`: key, venue, raw title, family, take (`pending` when none), the rule ids. */
  private def takeRows(families: Seq[IdentityResolver.RegionFamily], byKey: Map[ListingKey, Listing]): Seq[Seq[String]] =
    families.flatMap { family =>
      val id      = keyOf(family.listings.minBy(keyOf))
      val decided = family.decisions.flatMap(d => d.members.map(_ -> d)).toMap
      family.listings.toSeq.sortBy(keyOf).filter(byKey.contains).map { key =>
        val decision = decided.get(key)
        Seq(keyOf(key), clean(key.venue), clean(key.rawTitle), id, decision.flatMap(takeOf).getOrElse("pending"),
          list(decision.toSeq.flatMap(d => d.trace.rulesOf(key).map(_.toString) ++ d.trace.stage).map(_.toString).distinct))
      }
    }

  /** Which [[WhatIfAnswers.Source]] the sides read: `--answers offline` (the default here; the mirror's store alone) or
   *  `--answers live --answers-dir DIR` (the real services asked for what it lacks, TMDB's key from `TMDB_API_KEY`). */
  def answering(args: Seq[String], country: Country, clock: Clock): TmdbDocuments => WhatIfAnswers.Source = {
    def opt(name: String) = args.sliding(2).collectFirst { case Seq(`name`, value) => value }
    opt("--answers").getOrElse("offline") match {
      case "offline" => WhatIfAnswers.offline(_, country, clock)
      case "cached" =>
        val dir = Path.of(opt("--answers-dir").getOrElse(sys.error("--answers cached needs --answers-dir DIR (the local what-if store)")))
        WhatIfAnswers.cached(_, dir.resolve(country.code), country, clock)
      case "live" =>
        val configuration = settings.ProcessConfiguration.resolve()
        val key  = configuration.tmdbApiKey.getOrElse(sys.error("--answers live: no TMDB_API_KEY (secrets run movies TMDB_API_KEY -- ...)"))
        val dir  = Path.of(opt("--answers-dir").getOrElse(sys.error("--answers live needs --answers-dir DIR (the local what-if store)")))
        val wire = modules.wiring.HttpWiring.pacedWire(new tools.RealHttpFetch(tls = tools.TlsTrust.newContext()), configuration,
          new tools.InMemoryFleetHostPace, clock, Thread.sleep)
        WhatIfAnswers.live(_, dir.resolve(country.code), wire, key, country, clock)
      case other => sys.error(s"--answers $other: offline, cached or live")
    }
  }

  /** What a kept JVM holds between requests (`--serve`): the mirror's client, and each loaded corpus with its context and
   *  pins, by (country, moment, answers, mirror seed generation) -- the two newest, the dear part of a run (a corpus and its context are most of
   *  a head's wall time). The code is the JVM's own: one kept JVM per ref's tree. */
  final class Kept {
    val uri = "mongodb://127.0.0.1:28017/?directConnection=true"
    lazy val client: MongoClient = MongoClient(uri)
    private val held  = scala.collection.mutable.LinkedHashMap.empty[String, Loaded]
    private val turns = new tools.concurrent.SerialRunner // one corpus loaded at a time, the others wait for it
    def loaded(key: String)(load: => Loaded): (Loaded, Boolean) = turns.run {
      held.get(key).map(_ -> true).getOrElse {
        if held.size >= 2 then held.remove(held.head._1)
        val fresh = load
        held.update(key, fresh)
        fresh -> false
      }
    }
    def close(): Unit = turns.run { held.clear(); client.close() }
  }
  final case class Loaded(corpus: Corpus, context: CorpusContext, inputs: ResolveInputs)

  def main(args: Array[String]): Unit = {
    def opt(name: String) = args.toList.sliding(2).collectFirst { case List(`name`, value) => value }
    // the one wall clock of the program, handed to every request
    val clock = Clock.systemUTC()
    val kept = new Kept
    try opt("--serve") match {
      case Some(socket) =>
        tools.KeptJvm.serve(Path.of(socket), opt("--idle-minutes").fold(10)(_.toInt), "what-if", errToClient = true) { request =>
          run(request.toArray, kept, clock); 0
        }
      case None => run(args, kept, clock)
    } finally kept.close()
  }

  /** The seconds each phase of a side took, kept for `timings.tsv` and told on stderr as each ends. */
  private final class Timings(country: Country) {
    private val phases = scala.collection.mutable.ArrayBuffer.empty[Seq[String]]
    def timed[A](phase: String)(body: => A): A = {
      val started = tools.Stopwatch.start()
      val result  = body
      phases += Seq(phase, f"${started.seconds}%.1f")
      System.err.println(f"[what-if] ${country.code} $phase: ${started.seconds}%.1fs")
      result
    }
    def rows: Seq[Seq[String]] = phases.toSeq
  }

  /** The corpus of the side's `--at` moment and its context, loaded by `kept` unless it already holds them; whether it did. */
  private def loadedCorpus(kept: Kept, opt: String => Option[String], args: Seq[String], country: Country, at: Instant, db: MongoDatabase,
                           normalizer: TitleNormalizer, clock: Clock, timings: Timings): (Loaded, Boolean) = {
    // the mirror's seed generation (identity-what-if passes it): a corpus loaded off one copy is never served against
    // another, whose listings the same moment replays otherwise
    val loadKey = Seq(country.code, at.toString, opt("--answers").getOrElse("offline"), opt("--answers-dir").getOrElse(""),
      opt("--mirror-generation").getOrElse("")).mkString("|")
    kept.loaded(loadKey) { WhatIfAnswers.patient(Pause) {
      val inputs  = ResolveInputs.of(new MongoPinStore(Some(db)).all())
      val corpus  = timings.timed("corpus")(corpusAt(db, country, at, normalizer, answering(args, country, clock)))
      val context = timings.timed("context")(OlderRefs.generation(corpus.listings, corpus.lookups, normalizer, inputs.pins, inputs.decorations).context)
      Loaded(corpus, context, inputs)
    } }
  }

  /** One side's resolves of a loaded corpus, its files written to `out`; with `--final`, each beside its settled final take. */
  private final class SideResolve(loaded: Loaded, normalizer: TitleNormalizer, out: Path, withFinal: Boolean, timings: Timings) {
    private val Loaded(corpus, context, inputs) = loaded
    val byKey: Map[ListingKey, Listing] = corpus.listings.map(l => l.key -> l).toMap

    def region(listings: Iterable[Listing]): Seq[IdentityResolver.RegionFamily] = IdentityResolver.resolveRegion(listings, corpus.lookups, normalizer, inputs.calibration,
      inputs.pins, inputs.decorations, context)
    def all(): Seq[IdentityResolver.RegionFamily] = region(corpus.listings)

    def finalOf(families: Seq[IdentityResolver.RegionFamily], file: String, phase: String): Unit = if withFinal then {
      val members = families.flatMap(_.listings).toSet
      val listed  = corpus.listings.filter(l => members(l.key))
      val applies = new TakeFlips
      val agreed  = timings.timed(phase)(settled(families.flatMap(_.decisions), listed, corpus, applies))
      tsv(out.resolve(file), "key\tfinal\tbasis", finalRows(agreed, listed.map(_.key)))
      val (none, unsteady) = transientRows(applies, agreed, listed.map(_.key))
      val suffix = file.stripPrefix("final").stripSuffix(".tsv")
      tsv(out.resolve(s"transient$suffix.tsv"), "apply\tservedNone", none)
      tsv(out.resolve(s"unsteady$suffix.tsv"), "key\tfilms\ttakes", unsteady)
    }

    /** The BASE side: every family resolved, with prod's served take beside them (`prod.tsv`, from the mirror at `uri`). */
    def base(uri: String, country: Country): Unit = {
      val families = timings.timed("resolve-all")(all())
      tsv(out.resolve("takes.tsv"), "key\tvenue\trawTitle\tfamily\ttake\trules", takeRows(families, byKey))
      tsv(out.resolve("families.tsv"), "family\tblockKeys", families.map(f => Seq(keyOf(f.listings.minBy(keyOf)), list(f.blockKeys))))
      finalOf(families, "final.tsv", "settle-all")
      val prod  = tools.ProdMirror.open(uri, country)
      val sides = timings.timed("prod")(try WhatIfAnswers.patient(Pause)(prod.sides(corpus.listings.map(_.key))) finally prod.close())
      tsv(out.resolve("prod.tsv"), "key\tprod\tbasis", corpus.listings.map { l =>
        val (film, basis) = sides.get(l.key).fold(("missing", "-"))(_.take)
        Seq(keyOf(l.key), film, clean(basis))
      })
    }

    /** The HEAD side: the base families `select` names re-resolved, widened as [[affected]] says (`--whole`: every family too). */
    def head(select: Path, opt: String => Option[String], threads: Int, whole: Boolean): Unit = {
      val bySerial = corpus.listings.map(l => keyOf(l.key) -> l).toMap
      val selected = selection(Files.readAllLines(select, StandardCharsets.UTF_8).asScala.toSeq)
      val familiesFile = Path.of(opt("--families").getOrElse(sys.error("--families FILE: the base's families.tsv")))
      val baseTakes    = Path.of(opt("--base-takes").getOrElse(familiesFile.resolveSibling("takes.tsv").toString))
      val blockKeys    = Files.readAllLines(familiesFile, StandardCharsets.UTF_8).asScala.drop(1).map(_.split("\t", -1))
        .map(cols => cols(0) -> items(cols(1))).toMap
      val members      = Files.readAllLines(baseTakes, StandardCharsets.UTF_8).asScala.drop(1).map(_.split("\t", -1))
        .map(cols => cols(3) -> cols(0)).groupMap(_._1)(_._2)
      val base = blockKeys.toSeq.map { case (id, keys) => Family(id, members.getOrElse(id, Nil).toSet, keys) }
      val pool = tools.DaemonExecutors.boundedEC("what-if", threads)
      val decided = new java.util.concurrent.ConcurrentHashMap[Set[String], Seq[IdentityResolver.RegionFamily]]()
      val result = try timings.timed("resolve-selected")(affected(selected.filter(bySerial.contains), base, groups =>
        groups.map(g => pool.submit(() => { val r = region(g.toSeq.flatMap(bySerial.get)); decided.put(g, r); r })).map(_.get)
          .map(_.map(f => Resolved(f.listings.map(keyOf), f.blockKeys))))) finally { val _ = pool.shutdownNow() }
      tsv(out.resolve("takes.tsv"), "key\tvenue\trawTitle\tfamily\ttake\trules", result.groups.flatMap(g => takeRows(decided.get(g), byKey)))
      tsv(out.resolve("region.tsv"), "selected\tre-resolved\tgroups\trounds",
        Seq(Seq(selected.size.toString, result.listings.size.toString, result.groups.size.toString, result.rounds.toString)))
      finalOf(result.groups.flatMap(g => decided.get(g)), "final.tsv", "settle-selected")
      if whole then {
        val families = timings.timed("resolve-all")(all())
        tsv(out.resolve("takes-whole.tsv"), "key\tvenue\trawTitle\tfamily\ttake\trules", takeRows(families, byKey))
        finalOf(families, "final-whole.tsv", "settle-all")
      }
    }
  }

  /** One side of a what-if (the arguments above), over `kept`'s corpus when it holds this one. */
  def run(args: Array[String], kept: Kept, clock: Clock): Unit = {
    val mirrorArgs = new MirrorToolArgs(args.toSeq)
    val country    = mirrorArgs.country
    def opt(name: String) = mirrorArgs.opt(name)
    val at      = Instant.parse(opt("--at").getOrElse(sys.error("--at ISO: the mirror snapshot both sides resolve")))
    val out     = Path.of(opt("--out").getOrElse(sys.error("--out DIR")))
    val threads = opt("--threads").fold(6)(_.toInt)
    val select  = opt("--select").map(Path.of(_))
    Files.createDirectories(out)
    val timings    = new Timings(country)
    val db         = kept.client.getDatabase(_root_.settings.MongoMirror.databaseFor(country.mongoDb))
    val normalizer = TitleNormalizer.forCountry(country)
    val (loaded, warm) = loadedCorpus(kept, opt, args.toSeq, country, at, db, normalizer, clock, timings)
    if warm then System.err.println(s"[what-if] ${country.code}: the corpus and its context kept from an earlier request")
    val side = new SideResolve(loaded, normalizer, out, args.contains("--final"), timings)
    select.fold(side.base(kept.uri, country))(file => side.head(file, opt, threads, args.contains("--whole")))
    val corpus = loaded.corpus
    val asked  = corpus.answers.report()
    if asked.nonEmpty then System.err.println(s"[what-if] ${country.code} answers: $asked")
    Files.writeString(out.resolve("answers.txt"), asked + "\n", StandardCharsets.UTF_8)
    tsv(out.resolve("timings.tsv"), "phase\tseconds", timings.rows :+ Seq("listings", corpus.listings.size.toString) :+
      Seq("warm", if warm then "1" else "0"))
  }
}
