package services.scrapes

import models.{Cinema, CinemaMovie, Movie, Multikino, ScrapeAttempt, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, LocalDateTime}

/** A wrapper that adds one concern to an archive forwards every other question to the archive it wraps. */
class ForwardingScrapeArchiveSpec extends AnyFlatSpec with Matchers {

  private val at = Instant.parse("2026-07-28T12:00:00Z")
  private val dune = CinemaMovie(Movie("Dune"), Multikino, None, None, None, Seq.empty, Seq.empty,
    Seq(Showtime(LocalDateTime.of(2026, 8, 1, 18, 0), Some("https://book"))))

  private final class Wrapper(underlying: ScrapeArchiveRepository) extends ForwardingScrapeArchive(underlying)

  private def wrapped() = {
    val underlying = new InMemoryScrapeArchiveRepository
    underlying.record(ScrapeAttempt(Multikino, Cinema.cityOf(Multikino), at, listingComplete = true, films = Seq(dune)))
    (underlying, new Wrapper(underlying))
  }

  "A forwarding archive" should "answer every read as the archive it wraps does" in {
    val (underlying, wrapper) = wrapped()
    wrapper.enabled shouldBe true
    wrapper.find(Multikino) shouldBe underlying.find(Multikino)
    wrapper.read(Multikino).get shouldBe underlying.find(Multikino)
    wrapper.contentStamps() shouldBe underlying.contentStamps()

    val scanned = Vector.newBuilder[String]
    wrapper.scan(_.foreach(row => scanned += row.cinema.displayName)).isComplete shouldBe true
    scanned.result() shouldBe Seq(Multikino.displayName)

    val venues = Vector.newBuilder[String]
    wrapper.scanVenues(_ == Multikino)(_.foreach(row => venues += row.cinema.displayName)).isComplete shouldBe true
    venues.result() shouldBe Seq(Multikino.displayName)
    wrapper.scanVenues(_ != Multikino)(page => page shouldBe Nil).isComplete shouldBe true

    val lean = Vector.newBuilder[Int]
    wrapper.scanLean(_ == Multikino, _ => true)(page => lean += page.size).isComplete shouldBe true
    lean.result().nonEmpty shouldBe true
  }

  it should "store what a subclass hands it in the archive it wraps, and close it" in {
    val (underlying, wrapper) = wrapped()
    wrapper.close()
    underlying.find(Multikino) should not be empty
  }
}
