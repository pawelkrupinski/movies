package scripts

import models.{Country, FilmId, ListingKey}
import services.identity.{FilmIdMapping, IdSeeding, MongoFilmIdCounterStore}
import services.movies.MovieRepository
/**
 * Seeds the persisted FilmId map (`identity_film_ids`, docs/design/identity-resolver.md §16) from
 * today's films: every film id in `movies` or `movie_slots` gets the `Long` counter `IdAssigner`
 * will know it by, by [[services.identity.FilmIdCounters]]' rule — films already mapped keep their
 * counter, new ones follow the largest, largest film (most venue listings) first. Append-only: a run
 * never changes or removes an entry, and a second run over the same films adds nothing.
 *
 * Nothing serving reads the map; no FilmId changes. DRY RUN BY DEFAULT; `--apply` writes.
 *
 * {{{
 *   . scripts/local-mirror/prod-tunnel.sh && ensure_prod_tunnel
 *   sbt "worker/Test/runMain scripts.FilmIdCounterSeed"            # dry run, all countries
 *   sbt "worker/Test/runMain scripts.FilmIdCounterSeed --apply es"  # WRITE, Spain
 * }}}
 *
 * Mongo only; the reads are the backfill's keyset-paged scans.
 */
object FilmIdCounterSeed {

  /** Today's films: every id `movies` or `movie_slots` holds, each with its venue listings. */
  def films(slots: Seq[ListingKeyBackfill.SlotRow], movieIds: Seq[String]): Seq[IdSeeding.Film] = {
    val listings = slots.flatMap(r => ListingKey.ofSlotRow(r.slotKey, r.slot).map(r.filmId -> _)).groupMap(_._1)(_._2)
    (movieIds ++ slots.map(_.filmId)).distinct.sorted.map(id => IdSeeding.Film(FilmId(id), listings.getOrElse(id, Nil).toSet))
  }

  val commandLine: tools.CommandLine = tools.CommandLine("FilmIdCounterSeed", "Seeds the persisted FilmId map from today's films; a dry run unless --apply.",
    tools.CommandLine.Flag("apply", "write the missing map entries"))
    .withPositionals(tools.CommandLine.Positional("countries", "the countries seeded (default: every country)", repeatable = true))

  final case class Run(apply: Boolean, countries: Seq[Country])

  def runOf(arguments: tools.CommandLine.Arguments): Run =
    Run(arguments.flag("apply"), Some(arguments.countries("countries")).filter(_.nonEmpty).getOrElse(Country.all))

  def main(args: Array[String]): Unit = {
    val Run(apply, countries) = runOf(commandLine.parseOrExit(args))
    println(if apply then "APPLY — missing FilmId map entries will be WRITTEN." else "DRY RUN — nothing is written. Pass --apply to write.")
    countries.foreach(seed(_, apply))
    sys.exit(0)
  }

  private def seed(country: Country, apply: Boolean): Unit = {
    val (connection, database) = CountryDatabase.open(country)
    val started = tools.Stopwatch.start()
    val today   = films(ListingKeyBackfill.slotRows(database), ListingKeyBackfill.ids(database, MovieRepository.Collection))
    val mapping = new FilmIdMapping(new MongoFilmIdCounterStore(database))
    mapping.plan(today) match {
      case Left(why) => println(s"${country.displayName}: cannot seed — $why")
      case Right((current, additions)) =>
        println(f"${country.displayName}%-15s ${today.size} films (${today.count(_.listings.nonEmpty)} with venue listings) · " +
          s"map holds ${current.size} · ${additions.size} to add, counters ${additions.headOption.fold("-")(_.counter.toString)}" +
          s"..${additions.lastOption.fold("-")(_.counter.toString)}")
        additions.take(5).foreach(a => println(s"    ${a.counter} ← ${a.filmId}"))
        if apply then println(s"    wrote ${mapping.append(today).fold(why => s"nothing: $why", _.toString)} entr(ies)")
    }
    println(f"    ${started.seconds}%.1fs")
    connection.close()
  }
}
