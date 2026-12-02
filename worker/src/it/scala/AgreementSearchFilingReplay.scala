package integration

import models.Country
import org.mongodb.scala.MongoClient
import services.identity.MirrorWorld
import services.tmdb.{HistoryEntry, MongoIdentityHistory, TmdbKind, TmdbStore}
import tools.CommandLine

/**
 * THE DIFFERENTIAL PROOF of per-search filing ids (docs/design/search-filing-ids.md, "Stage 2's precondition"): prod's own
 * last hours of TMDB and family answers, replayed through the live stage over the LOCAL prod mirror (read-only; run
 * `scripts/local-mirror/freshness <cc>` first), both filings side by side. The mirror is rewound to `--hours` ago
 * (`MirrorWorld.at`: every answer as `identity_history` says it stood then), the model's resolution taken there and
 * prod's kept verdicts loaded -- a restart, trusted as of the boot, every receipt's search filed by its first apply. The
 * verdicts are today's, the answers a day older: a restart whose predecessor moved a day of answers unread, every
 * route of the boot's filing taken at once (the `boot` counts) -- and the stage settled. Then every answer entry since is written, in order, and announced on the feed as its store
 * announces it (a TMDB document under its key, a family answer under its id), an apply after each `--tick-seconds` of
 * them; last, a search no receipt reads is filed, so the shared id re-reads every kept receipt once more.
 *
 * The shared id ([[services.identity.vocabulary.Dependency.QueryFiled]]) re-reads every receipt's searches on each search
 * filing: the oracle. The shadow counts each receipt it finds moved as reached by its search's own filing or MISSED. A
 * clean run (0 missed) says per-search filings reach every receipt the shared filing reaches, over those hours' real
 * filings. Prints one `replay` line, each miss, and `CLEAN` or `MISSED`; fails (runMain's exit 1) on a miss.
 *
 *   scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingReplay --country de [--hours 24] [--tick-seconds 30]"
 */
object AgreementSearchFilingReplay {

  val commandLine: CommandLine = CommandLine("AgreementSearchFilingReplay",
    "Replays prod's last hours of answers through the agreement stage, per-search filings against the shared one.",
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
    if (!clean) throw new IllegalStateException(s"$country: per-search filings missed a receipt the shared filing reached")
  }

  private def replay(client: MongoClient, country: Country, now: java.time.Instant, hours: Int, tickSeconds: Int): Boolean = {
    val db      = client.getDatabase(settings.MongoMirror.databaseFor(country.mongoDb))
    val from    = now.minusSeconds(hours * 3600L)
    val world   = MirrorWorld.at(db, country, from, services.titles.TitleNormalizer.forCountry(country))
    val live    = new ShadowedAgreementStage(db, country, world, shadowed = true)
    val applies = live.settled()
    println(f"[$country] rewound to $from: ${live.resolution.decisions.size} decisions in ${live.resolvedSeconds}%.0f s, settled in $applies applies")
    val kinds   = Replayed.map(kind => HistoryEntry.answer(kind) -> kind).toMap
    val entries = new MongoIdentityHistory(db, new tools.TtlIndexMismatches).since(kinds.keys.toSeq, from.toEpochMilli)
      .filter(entry => entry.at <= now.toEpochMilli).sortBy(_.at)
    val (written, gone) = entries.partition(_.after.isDefined)
    val base    = (live.reached.get, live.missed.get)
    val ticks   = written.groupBy(entry => (entry.at - from.toEpochMilli) / (tickSeconds * 1000L)).toSeq.sortBy(_._1)
    ticks.foreach { case (_, batch) =>
      batch.foreach { entry =>
        val kind = kinds(entry.kind)
        live.rewrite(kind, entry.id, entry.after.get)
        live.feed.publish(announced(kind, entry))
      }
      live.apply()
    }
    // the oracle's last turn: a search no receipt reads filed, every kept receipt's searches read again by the shared id
    live.feed.publish(TmdbStore.keyOf(TmdbKind.Query, TmdbStore.titleSearchId(country.language.toLanguageTag, "search filing replay end")))
    live.apply()
    val (reached, missed) = (live.reached.get, live.missed.get)
    val byKind = written.groupBy(_.kind).toSeq.sortBy(_._1).map { case (kind, of) => s"${kinds(kind).collection} ${of.size}" }.mkString(", ")
    println(s"replay\t$country\t${hours}h\tboot reached ${base._1} missed ${base._2}\tanswers ${written.size} ($byKind; ${gone.size} deletions not replayed)\tticks ${ticks.size}" +
      s"\treached $reached\tmissed $missed\tindex ${live.reads.keys} documents")
    import scala.jdk.CollectionConverters.*
    live.misses.asScala.foreach { case (receipt, query, at) =>
      println(s"MISSED\t$country\treceipt $receipt\tsearch ${services.identity.vocabulary.Dependency.searchId(query)}\tchecked at $at")
    }
    println(if (missed == 0) s"CLEAN\t$country" else s"MISSED\t$country\t$missed")
    missed == 0
  }

  /** The key `entry`'s store announces its write under: a TMDB document's [[TmdbStore.keyOf]], a family answer's id. */
  private def announced(kind: TmdbKind, entry: HistoryEntry): String =
    if (kind == TmdbKind.Family) entry.id else TmdbStore.keyOf(kind, entry.id)
}
