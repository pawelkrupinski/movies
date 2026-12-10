package clients.tools

import models.{Cinema, CinemaMovie}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The tests any venue client's listing owes, whatever its site: films at all, every one the venue's own and showing. */
trait VenueListingBehaviours { self: AnyFlatSpec & Matchers =>

  /** One test of one row of a spec's venue table, named by its `label`. */
  protected def singleCinemaListing(label: String, movies: => Seq[CinemaMovie], cinema: Cinema): Unit =
    it should s"return a non-empty, single-cinema film list — $label" in {
      movies should not be empty
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      all(movies.map(_.showtimes)) should not be empty
    }

  /** One test of one client and venue, named by its `label`. */
  protected def check(label: String, cinema: Cinema)(fetch: => Seq[CinemaMovie]): Unit =
    label should "return films tagged with its cinema, each carrying showtimes" in {
      val movies = fetch
      movies should not be empty
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      movies.foreach(_.showtimes should not be empty)
    }

  /** A test a claim, for a client handed the `cinema` it tags its films with. */
  protected def listingTaggedWith(cinema: Cinema, movies: => Seq[CinemaMovie]): Unit = {
    it should "return a non-empty film list" in {
      movies should not be empty
    }

    it should "tag every film with the cinema passed in" in {
      movies.map(_.cinema).toSet shouldBe Set(cinema)
    }

    it should "give every film at least one showtime" in {
      all(movies.map(_.showtimes)) should not be empty
    }
  }
}
