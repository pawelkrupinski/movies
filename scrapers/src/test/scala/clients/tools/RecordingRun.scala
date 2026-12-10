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

  /** Fixtures from `directory` served as they are; a missing one of `hosts` fetched from `live`, `pace` apart, and written. */
  def gapFillingFetch(live: HttpFetch, directory: String, hosts: Set[String], pace: FiniteDuration): HttpFetch =
    new RecordMissingFetch(directory, hosts,
      PacedHttpFetch.perProcess(live, _ => Some(pace), Clock.systemUTC(), HostWait.parked(Sleep.BlockingMillis)))
}
