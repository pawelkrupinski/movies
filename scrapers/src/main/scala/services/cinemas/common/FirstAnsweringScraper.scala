package services.cinemas.common

import scala.util.{Failure, Success, Try}

import models.CinemaMovie

/**
 * A venue's ordered FALLBACK CHAIN as one scraper: each source in turn, serving the
 * first that lists a showtime. It is the `fallback` a [[SourceFallbackScraper]] hands
 * over to once the venue's primary keeps failing or comes back empty, so a German
 * venue whose primary is Cineamo falls to Filmstarts, then kinoheld, then
 * kinoprogramm.com — whichever of them still lists it — with the grace, the backoff
 * and the /uptime state that wrapper already keeps.
 *
 * A source that throws or lists nothing passes the venue on to the next. When none
 * lists a showtime, an empty answer from any of them is the chain's (the venue is
 * dark everywhere); only when EVERY source threw does the chain throw, with the first
 * source's error. The page failures of the source that served are the listing's
 * ([[ListingReads]]); a source that was passed over leaves none behind.
 */
class FirstAnsweringScraper(primary: CinemaScraper, fallbacks: Seq[CinemaScraper]) extends DelegatingCinemaScraper(primary) {
  private val sources: Seq[CinemaScraper] = primary +: fallbacks

  // The chain answers as its first link (its venue, its page, its completeness), but it
  // reaches every link's hosts.
  override def scrapeHosts: Set[String] = sources.flatMap(_.scrapeHosts).toSet

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val (movies, reads) =
      FirstAnsweringScraper.answer(sources.iterator.map(source => ListingReads.during(Try(source.fetch())))).fold(throw _, identity)
    reads.failed.foreach(ListingReads.pageFailed(_))
    movies
  }
}

/** A [[FirstAnsweringScraper]] serving a venue whose primary reads its films' pages (`details`): it reads them still. */
final class FirstAnsweringDetailScraper(primary: CinemaScraper, protected val details: DetailEnricher, fallbacks: Seq[CinemaScraper])
  extends FirstAnsweringScraper(primary, fallbacks) with DelegatingDetails

object FirstAnsweringScraper {

  /** The chain as a VENUE's own scraper, which reads the films' pages when its primary does. */
  def of(primary: CinemaScraper, fallbacks: Seq[CinemaScraper]): FirstAnsweringScraper = primary match {
    case details: DetailEnricher => new FirstAnsweringDetailScraper(primary, details, fallbacks)
    case _                       => new FirstAnsweringScraper(primary, fallbacks)
  }

  /** The chain's answer from its sources' `attempts`, each one read only once every source before it was passed over:
   *  the first listing a showtime; else, when none does, the first that answered at all (the venue is dark
   *  everywhere); else -- every source threw -- the first source's error. */
  def answer(attempts: Iterator[(Try[Seq[CinemaMovie]], ListingReads)]): Either[Throwable, (Seq[CinemaMovie], ListingReads)] = {
    val (passedOver, rest) = attempts.span { case (attempt, _) => !attempt.toOption.exists(_.exists(_.showtimes.nonEmpty)) }
    val seen = passedOver.toVector
    rest.nextOption().orElse(seen.collectFirst { case answered @ (Success(_), _) => answered }) match {
      case Some((attempt, reads)) => attempt.map(_ -> reads).toEither
      case None                   =>
        Left(seen.collectFirst { case (Failure(error), _) => error }.getOrElse(new IllegalStateException("no source was asked")))
    }
  }
}
