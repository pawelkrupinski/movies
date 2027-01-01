package clients.rialto

import org.scalatest.matchers.should.Matchers
import clients.tools.{FakeHttpFetch, FixtureFile}
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.pl.RialtoClient

import java.nio.file.{Files, Paths}

/**
 * Rialto's per-film event page heads the description with a genre+runtime line:
 *   <p class="movie-parameters">Dramat, Komedia | 120 min</p>
 *   <p class="movie-parameters">Animowany | 55 min</p>
 * The genre is absent from the repertoire listing, so it's parsed off the event
 * page the client already fetches for showtimes. The recorded `wydarzenie`
 * fixture carries the multi-genre "Dramat, Komedia" form.
 */
class RialtoGenreSpec extends AnyFlatSpec with Matchers {

  private val client = new RialtoClient(new FakeHttpFetch("rialto"))

  private val recordedEventPage: String =
    new String(Files.readAllBytes(
      Paths.get("test/resources/fixtures/rialto/www.kinorialto.poznan.pl/wydarzenie")))

  "RialtoClient.parseGenres" should "split the comma-separated list from the recorded event page" in {
    client.parseGenres(recordedEventPage) shouldBe Seq("Dramat", "Komedia")
  }

  it should "split a space-separated genre list (the form Rialto now serves)" in {
    client.parseGenres(
      """<p class="movie-parameters">Przygodowy Horror Sci-Fi | Od lat 12 | 99 min</p>"""
    ) shouldBe Seq("Przygodowy", "Horror", "Sci-Fi")
  }

  it should "split a slash-separated genre list without emitting the slash as a genre" in {
    client.parseGenres(
      """<p class="movie-parameters">Fantastyczny / romantyczny | 90 min</p>"""
    ) shouldBe Seq("Fantastyczny", "Romantyczny")
  }

  it should "read a single genre before the runtime pipe" in {
    client.parseGenres("""<p class="movie-parameters">Animowany | 55 min</p>""") shouldBe Seq("Animowany")
  }

  it should "not mistake the age-rating segment for a genre when the film has none" in {
    client.parseGenres("""<p class="movie-parameters">Od lat 12 | 99 min</p>""") shouldBe empty
  }

  // Poland's convergence leg (run 37184550126): Rialto's page for "Romeo i Julia" (id=164262),
  // re-read the next day, said "Gatunek nieznany" ("genre unknown") where the day before it
  // said "Dramat, ekranizacja" — split on whitespace into the genres "Gatunek" and "Nieznany",
  // which then overruled the slot's real ones. Recorded page from that run's enrichment tree.
  it should "read the page's own \"genre unknown\" placeholder as no genre, not as two genres" in {
    val unknown = FixtureFile.read("test/resources/fixtures/rialto-genre-unknown/romeo-i-julia.html")
    client.parseGenres(unknown) shouldBe empty
    client.parseGenres("""<p class="movie-parameters">gatunek nieznany | 90 min</p>""") shouldBe empty
  }

  it should "ignore a duration-only line with no genre" in {
    client.parseGenres("""<p class="movie-parameters">90 min</p>""") shouldBe empty
  }

  it should "return empty when the marker is absent" in {
    client.parseGenres("<p>no parameters here</p>") shouldBe empty
  }

  it should "read a runtime of more than two digits, or one spaced widely, and a wide-spaced placeholder, as no genre" in {
    client.parseGenres("""<p class="movie-parameters">120 min | 120 min</p>""") shouldBe empty
    client.parseGenres("""<p class="movie-parameters">120  min | 120 min</p>""") shouldBe empty
    client.parseGenres("""<p class="movie-parameters">gatunek  nieznany | 90 min</p>""") shouldBe empty
    client.parseGenres("""<p class="movie-parameters">Od lat 16 | 99 min</p>""") shouldBe empty
  }

  it should "split genres written with a comma and a space between them" in {
    client.parseGenres("""<p class="movie-parameters">Dramat, Komedia  / Thriller | 99 min</p>""") shouldBe Seq("Dramat", "Komedia", "Thriller")
  }
}
