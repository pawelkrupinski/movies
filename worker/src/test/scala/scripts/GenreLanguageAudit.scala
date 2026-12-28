package scripts

import models.{Country, Filmweb, Source, StoredMovieRecord, Tmdb}
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer
import tools.CommandLine

/**
 * Read-only diagnostic: for a country's corpus, report WHICH source slot supplies
 * each row's effective genres and what language each `Tmdb` slot was enriched in,
 * so a "German site shows Polish genres" complaint can be pinned on the right
 * source (a stale pre-locale-fix `Tmdb` slot vs the always-Polish `Filmweb` slot
 * vs a cinema slot) instead of guessed at.
 *
 * The stamp tally at the bottom shows how much of the corpus still holds a `Tmdb` slot
 * enriched in a language other than the deployment's own tag.
 *
 * Run against a prod tunnel:
 *   . scripts/local-mirror/prod-tunnel.sh && ensure_prod_tunnel   # ssh forward to mongo-1
 *   sbt "worker/Test/runMain scripts.GenreLanguageAudit de"
 *   sbt "worker/Test/runMain scripts.GenreLanguageAudit de 'Super Mario Galaxy'"  # one film
 */
object GenreLanguageAudit {

  /** Genre names only Polish uses — enough to flag a slot as Polish-sourced. */
  private val PolishGenres = Set(
    "familijny", "komedia", "przygodowy", "animacja", "dramat", "obyczajowy",
    "sensacyjny", "kryminał", "wojenny", "historyczny", "dokumentalny",
    "muzyczny", "romans", "psychologiczny", "fantastyka", "biograficzny",
    "katastroficzny", "erotyczny", "familijne", "przygodowe")

  private def isPolish(genres: Seq[String]): Boolean =
    genres.exists(g => PolishGenres.contains(g.trim.toLowerCase(java.util.Locale.ROOT)))

  private val clock = java.time.Clock.systemUTC()
  // The latest year a title may name (`LatestTitleYear`), read off this clock once: the run is one unit of work.
  private given LatestTitleYear = LatestTitleYear.of(clock)

  val commandLine: CommandLine = CommandLine("GenreLanguageAudit", "Reports which source supplies each row's genres, and each Tmdb slot's language.")
    .withPositionals(CommandLine.Positional("country", "the country audited (default: de)"),
      CommandLine.Positional("title", "only the rows whose title holds this, each printed in full"))

  final case class Run(country: Country, title: Option[String])

  def runOf(arguments: CommandLine.Arguments): Run =
    Run(arguments.country("country").getOrElse(Country.Germany), arguments.positional("title"))

  /** One row as the audit sees it: the effective genres, the Tmdb stamp, the display logic's answer and every slot's title. */
  private def printRow(s: StoredMovieRecord, titleNormalizer: TitleNormalizer): Unit = {
    val r = s.record
    println(s"=== row key: '${s.title}' (${s.year.fold("-")(_.toString)})  tmdbId=${r.tmdbId.fold("-")(_.toString)}")
    println(s"    EFFECTIVE genres: ${r.genres.mkString(", ")}")
    println(s"    Tmdb slot language stamp: ${r.data.get(Tmdb).flatMap(_.language).getOrElse("(unstamped)")}")
    // Run the REAL display logic over the REAL stored record: if this already
    // yields a local-language title, the row is fine and any Polish still on the
    // page is a stale read-model projection, not a domain-logic bug.
    println(s"    displayTitle(from key) -> '${r.displayTitle(s.title, titleNormalizer)}'")
    println(s"    sanitize(key)='${titleNormalizer.sanitize(s.title)}'")
    r.data.toSeq.collectFirst { case (_, sd) if sd.title.nonEmpty =>
      println(s"    sanitize(cinema title)='${titleNormalizer.sanitize(sd.title.get)}'")
    }
    // The row KEY (what the page displays) is separate from any slot's title —
    // a Polish key can outlive correctly-localized slots, so print both.
    println(f"    ${"SLOT"}%-45s ${"TITLE"}%-40s GENRES")
    r.data.toSeq.sortBy(_._1.displayName).foreach { case (slot, sd) =>
      if sd.genres.nonEmpty || sd.title.nonEmpty then
        println(f"    ${slot.displayName}%-45s ${sd.title.getOrElse("-")}%-40s ${sd.genres.mkString(", ")}")
    }
    println()
  }

  // Which slot is the effective genres list actually coming from?
  def winningSlot(r: models.MovieRecord): String =
    if r.genres.isEmpty then "(none)"
    else if r.data.get(Tmdb).exists(_.genres.nonEmpty) then "Tmdb"
    else if r.data.get(Filmweb).exists(_.genres.nonEmpty) then "Filmweb"
    else "cinema"

  /** The Tmdb slots' enrichment-language stamps, each marked stale when it is not the deployment's own tag. */
  private def printStampTally(rows: Seq[StoredMovieRecord], country: Country): Unit = {
  // The stamp is the authoritative signal (the word-list above only catches
  // distinctly-Polish spellings, so it UNDER-counts). Anything not on the
  // deployment's own tag is stale.
  val expected = country.language.toLanguageTag
  // Distinguish "no Tmdb slot at all" (never resolved — nothing to
  // correct) from "Tmdb slot present but unstamped" (a genuinely stale legacy row).
  // Collapsing the two makes a healthy corpus look like it has permanent stale debt.
  val byTag = rows.map { s =>
    s.record.data.get(Tmdb) match {
      case None                              => "(no Tmdb slot — unresolved)"
      case Some(slot) if slot.language.isEmpty && slot.genres.isEmpty && slot.synopsis.isEmpty &&
                         slot.countries.isEmpty && slot.title.isEmpty => "(Tmdb slot, no localized text)"
      case Some(slot)                        => slot.language.getOrElse("(unstamped → pl-PL)")
    }
  }.groupBy(identity).view.mapValues(_.size).toSeq.sortBy(-_._2)
  println(s"\nTmdb slot enrichment-language stamp (deployment expects $expected):")
  byTag.foreach { case (tag, n) =>
    // Only a stamped-but-wrong or unstamped-WITH-text slot is stale.
    val due = tag == "(unstamped → pl-PL)" || (!tag.startsWith("(") && !tag.startsWith(expected))
    println(f"  $tag%-32s $n${if due then "   ← stale" else ""}")
  }
  }

  def main(args: Array[String]): Unit = {
    val Run(country, filter) = runOf(commandLine.parseOrExit(args))
    val dbName  = country.mongoDb
    val (conn, db) = CountryDatabase.open(country)
    // The audited country's rules: its rows' keys were sanitized by them, not by Poland's.
    val titleNormalizer = TitleNormalizer.forCountry(country)
    val repo = AmbientMovieRepository.over(Some(db), titleNormalizer, clock)
    val all  = repo.findAll()
    val rows = all.filter(s => filter.forall(f => s.title.toLowerCase(java.util.Locale.ROOT).contains(f.toLowerCase(java.util.Locale.ROOT))))

    println(s"${country.displayName} ($dbName): ${all.size} rows, ${rows.size} matched\n")

    if filter.isDefined then rows.foreach(printRow(_, titleNormalizer))

    val bySource = rows.map(s => winningSlot(s.record))
      .groupBy(identity).view.mapValues(_.size).toSeq.sortBy(-_._2)
    println("effective genres supplied by:")
    bySource.foreach { case (src, n) => println(f"  $src%-12s $n") }

    def polishCount(pick: models.MovieRecord => Seq[String]) = rows.count(s => isPolish(pick(s.record)))
    def slot(so: Source)(r: models.MovieRecord) = r.data.get(so).map(_.genres).getOrElse(Seq.empty)

    println(s"\nEFFECTIVE genres look Polish: ${polishCount(_.genres)} / ${rows.size}")
    println(s"Tmdb slot holds Polish genres:    ${polishCount(slot(Tmdb))} / ${rows.size}")
    println(s"Filmweb slot holds Polish genres: ${polishCount(slot(Filmweb))} / ${rows.size}")

    printStampTally(rows, country)

    println("\nsample of rows with Polish effective genres:")
    rows.filter(s => isPolish(s.record.genres)).take(15).foreach { s =>
      println(s"  - ${s.title}: ${s.record.genres.mkString(", ")}  [from ${winningSlot(s.record)}]")
    }

    conn.close()
    sys.exit(0)
  }
}
