package services.cinemas.common

import models.GermanCinema
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime

/** How a venue's shows fold into one row per film. */
class KinoheldToMoviesSpec extends AnyFlatSpec with Matchers {

  private def show(film: KinoheldClient.Film) = KinoheldClient.Show(film, LocalDateTime.of(2026, 11, 5, 20, 0), None, None, Nil)

  "KinoheldClient.toMovies" should "keep a film without a kinoheld id apart from one whose id spells another film's title" in {
    val movies = KinoheldClient.toMovies(
      Seq(show(KinoheldClient.Film(id = Some("Dune"), title = "Arrival")), show(KinoheldClient.Film(id = None, title = "Dune"))),
      new GermanCinema("Testkino", "Testkino"))
    movies.map(_.movie.title).sorted shouldBe Seq("Arrival", "Dune")
  }
}
