package clients.tools

import models.{TimeZones, VenueClock}
import _root_.tools.{CommandLine, HttpFetch}

import java.time.LocalDate

/** The command line every live venue measure shares (WriteTicketsolve, WriteSpektrix, WriteSavoy): `--record` to
 *  re-record the captures the client's spec replays, then the venues to run, every one when none is named. A name the
 *  tool does not know stops it — `args.filterNot(_ == "--record")` read a mistyped `--recrod` or venue as a venue no
 *  entry matched, and the run measured nothing and said nothing. */
object VenueMeasure {

  final case class Run(record: Boolean, venues: Set[String]) {
    def wants(name: String): Boolean = venues.isEmpty || venues(name)
  }

  def commandLine(tool: String, summary: String): CommandLine =
    CommandLine(tool, summary, CommandLine.Flag("record", "re-record the captures the client's spec replays"))
      .withPositionals(CommandLine.Positional("venues", "only these (default: every one)", repeatable = true))

  /** A measure's program: the command line it takes and the run an argument list asks of the venues it knows. */
  trait Program {
    /** Every venue the program can be asked for. */
    protected def known: Seq[String]

    def commandLine: CommandLine

    final def runOf(arguments: CommandLine.Arguments): Run = VenueMeasure.runOf(arguments, known)
  }

  /** The run asked, every venue named one of `known`. */
  def runOf(arguments: CommandLine.Arguments, known: Seq[String]): Run = {
    val named = arguments.positionalsFrom("venues")
    named.filterNot(known.contains).foreach(name => arguments.fail(s"no venue '$name' (one of ${known.distinct.mkString(", ")})"))
    Run(arguments.flag("record"), named.toSet)
  }

  /** A program measuring every venue of one ticketing `platform`, each named by its client there: `--record` re-records the
   *  captures of the clients `recorded` names, the ones the platform's spec replays; the rest are read live. */
  abstract class PlatformProgram[V](tool: String, platform: String, recorded: Set[String]) extends Program {
    protected def venues: Seq[V]

    /** The venue's name on the platform. */
    protected def client(venue: V): String

    protected def cinema(venue: V): models.Cinema

    /** The venue's listing read through `http`. */
    protected def fetch(venue: V, http: HttpFetch, today: LocalDate): Seq[models.CinemaMovie]

    final val commandLine: CommandLine = VenueMeasure.commandLine(tool, s"Measures every UK $platform venue live.")

    protected final def known: Seq[String] = venues.map(client)

    protected final def measure(args: Array[String], live: HttpFetch): Unit = {
      val run   = this.runOf(commandLine.parseOrExit(args))
      val today = VenueClock.system.today(TimeZones.UnitedKingdom)
      venues.filter(venue => run.wants(client(venue))).foreach { venue =>
        val http = if run.record && recorded(client(venue)) then new RecordingHttpFetch(platform.toLowerCase(java.util.Locale.ROOT), live) else live
        report(cinema(venue), client(venue))(fetch(venue, http, today))
      }
    }
  }

  /** One measure line of `cinema` read through `client`: its films, their showtimes and the last day listed -- or what the fetch failed with. */
  private def report(cinema: models.Cinema, client: String)(fetch: => Seq[models.CinemaMovie]): Unit =
    scala.util.Try(fetch).fold(
      e => println(s"MEASURE\t${cinema.displayName}\t$client\tFAILED ${e.getMessage}"),
      movies => println(s"MEASURE\t${cinema.displayName}\t$client\t${totals(movies)}"))

  /** A listing's films, their showtimes and the last day listed, tab-separated. */
  def totals(movies: Seq[models.CinemaMovie]): String = {
    val times = movies.flatMap(_.showtimes)
    s"${movies.size}\t${times.size}\t${times.map(_.dateTime.toLocalDate).maxOption.fold("")(_.toString)}"
  }
}
