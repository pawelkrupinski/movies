package clients.tools

import tools.{HostWait, HttpFetch, PacedHttpFetch, Sleep}

import java.time.{Clock, LocalDate}
import scala.concurrent.duration.FiniteDuration

/** What the replay-first recording programs (WriteCineamo, WriteKinoheld, WriteKinoprogramm, WriteSecondFeedFacts) share:
 *  the recording day they are asked for and the paced fetch that fills only the named hosts' gaps. */
object RecordingRun {

  /** The recording day: the program's one argument, `yyyy-MM-dd`. */
  def dayOf(args: Array[String], tool: String): LocalDate =
    LocalDate.parse(args.headOption.getOrElse(sys.error(s"usage: $tool <yyyy-MM-dd>")))

  /** Fixtures from `directory` served as they are; a missing one of `hosts` fetched from `live`, `pace` apart by `clock`, and written. */
  def gapFillingFetch(live: HttpFetch, directory: String, hosts: Set[String], pace: FiniteDuration, clock: Clock): HttpFetch =
    new RecordMissingFetch(directory, hosts,
      PacedHttpFetch.perProcess(live, _ => Some(pace), clock, HostWait.parked(Sleep.BlockingMillis)))

  /** One line of what `films` came to: how many, their showtimes and the last day listed. */
  def report(venue: String, films: Seq[models.CinemaMovie]): Unit = {
    val showtimes = films.flatMap(_.showtimes)
    println(s"$venue: ${films.size} films, ${showtimes.size} showtimes, ${showtimes.map(_.dateTime.toLocalDate).maxOption.fold("-")(_.toString)} last day")
  }

  /** As [[report]], with the days the showtimes span. */
  def reportDays(venue: String, films: Seq[models.CinemaMovie]): Unit = {
    val showtimes = films.flatMap(_.showtimes)
    val days      = showtimes.map(_.dateTime.toLocalDate).distinct.sorted
    println(s"$venue: ${films.size} films, ${showtimes.size} showtimes, ${days.size} days ${days.headOption.fold("-")(_.toString)} .. ${days.lastOption.fold("-")(_.toString)}")
  }
}
