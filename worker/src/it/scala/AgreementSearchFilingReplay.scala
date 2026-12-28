package integration

import models.Country
import org.mongodb.scala.MongoClient
import services.identity.MirrorWorld
import services.tmdb.{HistoryEntry, MongoIdentityHistory, TmdbKind, TmdbStore}
import tools.CommandLine

/**
 * THE DIFFERENTIAL PROOF of per-search filing ids (docs/design/search-filing-ids.md, 4a): prod's own last hours of TMDB
 * and family answers, replayed through the live stage over the LOCAL prod mirror (read-only; run
 * `scripts/local-mirror/freshness <cc>` first). The mirror is rewound to `--hours` ago (`MirrorWorld.at`: every answer as
 * `identity_history` says it stood then), the model's resolution taken there and prod's kept verdicts loaded -- a
 * restart, trusted as of the boot, every receipt's search filed by its first apply -- and the stage settled. Then every
 * answer entry since is written, in order, and announced on the feed as its store announces it (a TMDB document under
 * its key, a family answer under its id), an apply after each `--tick-seconds` of them.
 *
 * THE ORACLE reads, outside the stage's index, what every search a kept receipt names answers before and after each
 * tick's writes (the store's lookups untracked: [[LiveAgreementStage.modelReads]]). A search whose answer moved in a
 * tick is REACHED when the tick's filings name its own id ([[services.identity.vocabulary.Dependency.searchId]]: what
 * re-reads the receipts naming it), else MISSED: a route from a store document to the searches that read it that the
 * index lacks, a receipt standing on an answer that moved. A clean run (0 missed) says per-search filings reach every
 * search a kept receipt reads whose answer those hours' real filings moved. Prints one `replay` line, each miss, and
 * `CLEAN` or `MISSED`; fails (runMain's exit 1) on a miss.
 *
 *   scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingReplay --country de [--hours 24] [--tick-seconds 30]"
 */
object AgreementSearchFilingReplay {

  val commandLine: CommandLine = CommandLine("AgreementSearchFilingReplay",
    "Replays prod's last hours of answers through the agreement stage, every moved search a kept receipt reads reached by its own filing.",
    CommandLine.Value("country", "cc", "the mirror's country (required)"),
    CommandLine.Value("hours", "n", "how far back the replay starts", default = Some("24")),
    CommandLine.Value("tick-seconds", "n", "an apply after each so many seconds of answers (prod applies about every 30 s)", default = Some("30")))

  /** The answer kinds replayed: what the stage's searches and family questions read. */
  private val Replayed = Seq(TmdbKind.Query, TmdbKind.Film, TmdbKind.Person, TmdbKind.Family)

  def main(args: Array[String]): Unit = {
    val parsed  = commandLine.parseOrExit(args)
    val code    = parsed.required("country")
    val country = Country.all.find(_.code == code).getOrElse(sys.error(s"no country $code"))
    val client  = MongoClient("mongodb://127.0.0.1:28017/?directConnection=true")
    // the program's one wall clock: the mirror's moment the replay ends at
    val now     = java.time.Clock.systemUTC().instant()
    val clean   = try replay(client, country, now, parsed.requiredInt("hours"), parsed.requiredInt("tick-seconds")) finally client.close()
    // thrown, not sys.exit: runMain runs inside the kept sbt server, whose JVM an exit takes down
    if !clean then throw new IllegalStateException(s"$country: a search a kept receipt reads moved with no filing of its own")
  }

  private def replay(client: MongoClient, country: Country, now: java.time.Instant, hours: Int, tickSeconds: Int): Boolean = {
    val db      = client.getDatabase(settings.MongoMirror.databaseFor(country.mongoDb))
    val from    = now.minusSeconds(hours * 3600L)
    val world   = MirrorWorld.at(db, country, from, services.titles.TitleNormalizer.forCountry(country))
    val live    = new LiveAgreementStage(db, country, world)
    val applies = live.settled()
    println(f"[$country] rewound to $from: ${live.resolution.decisions.size} decisions in ${live.resolvedSeconds}%.0f s, settled in $applies applies")
    val kinds   = Replayed.map(kind => HistoryEntry.answer(kind) -> kind).toMap
    val entries = new MongoIdentityHistory(db, new tools.TtlIndexMismatches).since(kinds.keys.toSeq, from.toEpochMilli)
      .filter(entry => entry.at <= now.toEpochMilli).sortBy(_.at)
    val (written, gone) = entries.partition(_.after.isDefined)
    val oracle  = new Oracle(live)
    oracle.named()
    val ticks   = written.groupBy(entry => (entry.at - from.toEpochMilli) / (tickSeconds * 1000L)).toSeq.sortBy(_._1)
    ticks.foreach { case (tick, batch) =>
      val before = live.families.version
      batch.foreach { entry =>
        val kind = kinds(entry.kind)
        live.rewrite(kind, entry.id, entry.after.get)
        live.feed.publish(announced(kind, entry))
      }
      oracle.moved(tick, live.families.changedSince(before))
      live.apply()
      oracle.named()
    }
    val byKind = written.groupBy(_.kind).toSeq.sortBy(_._1).map { case (kind, of) => s"${kinds(kind).collection} ${of.size}" }.mkString(", ")
    println(s"replay\t$country\t${hours}h\tanswers ${written.size} ($byKind; ${gone.size} deletions not replayed)\tticks ${ticks.size}" +
      s"\tsearches named ${oracle.size}\tmoved: reached ${oracle.reached}\tmissed ${oracle.misses.size}\tindex ${live.reads.keys} documents")
    oracle.misses.foreach { case (tick, query) =>
      println(s"MISSED\t$country\ttick $tick\tsearch ${services.identity.vocabulary.Dependency.searchId(query)}")
    }
    println(if oracle.misses.isEmpty then s"CLEAN\t$country" else s"MISSED\t$country\t${oracle.misses.size}")
    oracle.misses.isEmpty
  }

  /** What every search a kept receipt of `live` names answers, read outside the stage's index, tick after tick. */
  private final class Oracle(live: LiveAgreementStage) {
    import services.identity.vocabulary.{CandidateQuery, Dependency, Question}
    private val answers = scala.collection.mutable.HashMap.empty[CandidateQuery, Long]
    var reached = 0
    val misses  = scala.collection.mutable.ArrayBuffer.empty[(Long, CandidateQuery)]
    def size: Int = answers.size
    private def answer(query: CandidateQuery): Long = Dependency.digest(live.modelReads.candidates(query))
    /** The searches the kept receipts name now, each read as it answers: those no receipt names any more dropped. */
    def named(): Unit = {
      val now = live.verdicts.all().iterator.flatMap(_.reads.keysIterator).collect { case Dependency.Lookup(_, _, Question.Candidate(query)) => query }.toSet
      answers.filterInPlace((query, _) => now(query))
      now.foreach(query => if !answers.contains(query) then answers(query) = answer(query))
    }
    /** A tick's writes made, `filed` the ids its filings named: each named search whose answer moved, reached or missed. */
    def moved(tick: Long, filed: Option[Set[String]]): Unit = answers.keys.toSeq.foreach { query =>
      val digest = answer(query)
      if digest != answers(query) then {
        if filed.forall(_(Dependency.searchId(query))) then reached += 1 else misses += tick -> query
        answers(query) = digest
      }
    }
  }
  /** The key `entry`'s store announces its write under: a TMDB document's [[TmdbStore.keyOf]], a family answer's id. */
  private def announced(kind: TmdbKind, entry: HistoryEntry): String =
    if kind == TmdbKind.Family then entry.id else TmdbStore.keyOf(kind, entry.id)
}
