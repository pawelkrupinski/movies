package clients.alternatywy

import models.KinoAlternatywy
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.DetailEnricher
import services.cinemas.pl.AlternatywyClient

import java.time.{LocalDate, LocalDateTime}
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Replays a recorded capture of Kino Alternatywy's own WordPress repertoire page
 * (2026-06, base64 image placeholders stripped). Asserts the auditorium ("sala:")
 * screenings are assembled with the right title/date/time/room, that the page's
 * non-auditorium rows (Galeria/inne) and the duplicate slider tiles are dropped,
 * and that the title cleanup handles the page's varied alt-text quoting.
 */
class AlternatywyClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today  = LocalDate.of(2026, 6, 7)
  private val client = new AlternatywyClient(new FakeHttpFetch("alternatywy"), today = today, titles = titleNormalizer)
  private lazy val movies = client.fetch()

  "AlternatywyClient" should "assemble the sala: auditorium screenings from the repertoire page" in {
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoAlternatywy)
    all(movies.map(_.showtimes)) should not be empty
    all(movies.map(_.movie.title.trim)) should not be empty
    // Every showtime falls in the captured June 2026 window, with the year inferred.
    movies.flatMap(_.showtimes).map(_.dateTime.toLocalDate).foreach { d =>
      d.getYear shouldBe 2026
      d.getMonthValue shouldBe 6
    }
  }

  it should "keep exactly the seven sala: titles and drop Galeria/inne rows" in {
    movies.map(_.movie.title).toSet shouldBe Set(
      "Zemsta", "Sztuka Podróżowania", "Wielkie Artystki",
      "Sztuka Podróżowania – edycja specjalna", "Bravo lata 90!",
      "Głosem malowane", "Flying Lion Adam Święs Trio"
    )
    // Galeria ("Szukając…") and inne ("Wycinki", "…na dniach Ursynowa") are not screenings.
    val titles = movies.map(_.movie.title).mkString(" | ")
    titles should not include "Wycinki"
    titles should not include "Szukając"
  }

  it should "pin a concrete screening with its room, poster and detail link" in {
    val zemsta = movies.find(_.movie.title == "Zemsta").value
    val st     = zemsta.showtimes.find(_.dateTime == LocalDateTime.of(2026, 6, 7, 18, 0)).value
    st.room.value shouldBe "Szekspir"
    st.bookingUrl shouldBe None
    zemsta.filmUrl.value should startWith("https://alternatywy.art/")
    zemsta.posterUrl.value should startWith("https://alternatywy.art/")
  }

  it should "read each poster's full-size original, not the listing's small WordPress copy" in {
    movies.flatMap(_.posterUrl).filter(models.ResizedPoster.isSmall) shouldBe empty
  }

  "cleanTitle" should "strip the Okładka prefix and typographic quotes" in {
    AlternatywyClient.cleanTitle("Okładka „Zemsta”", titleNormalizer) shouldBe "Zemsta"
    AlternatywyClient.cleanTitle("Okładka Wielkie Artystki", titleNormalizer) shouldBe "Wielkie Artystki"
    AlternatywyClient.cleanTitle("Okładka \"Bravo lata 90!\"", titleNormalizer) shouldBe "Bravo lata 90!"
    AlternatywyClient.cleanTitle("Okładka „Flying Lion”  Adam Święs Trio", titleNormalizer) shouldBe "Flying Lion Adam Święs Trio"
  }

  it should "fetch synopsis, director, and production country/year from the detail page" in {
    val d = client.fetchFilmDetail(
      "https://alternatywy.art/500-mil-rezyseria-morgan-matthews-irlandia-wielka-brytania-cypr-2026/").value
    d.director        should contain("Morgan Matthews")
    d.countries       should contain allOf ("Irlandia", "Wielka Brytania", "Cypr")
    d.releaseYear     shouldBe Some(2026)
    d.synopsis.value  should include("Finn")
  }

  /** The same block, one line lower. Alternatywy prefixes a strand banner ("Skarby Teatru
   *  Telewizji") above the credits on its cycle screenings, which pushes "reżyseria:" off
   *  the first line — and the parser used to require the h2 to START with it, so it found
   *  nothing at all: no director, no country, no year.
   *
   *  That silence is expensive. `Makbet` is a title TMDB holds six films under (1969,
   *  2010, undated, 2024, plus two English "Macbeth"), and with no year and no director the
   *  resolver has nothing to choose on. Production picked the 2010 stub — the wrong film —
   *  and the row is stuck there. Andrzej Wajda + 1969 is exactly what tells them apart. */
  it should "read the credits when a strand banner sits above them" in {
    val d = client.fetchFilmDetail(
      "https://alternatywy.art/makbet-skarby-teatru-telewizji-rezyseria-andrzej-wajda-polska-1969-" +
      "spotkanie-z-magdalena-zawadzka-i-projekcja-spektaklu/").value
    d.director    should contain("Andrzej Wajda")
    d.countries   should contain("Polska")
    d.releaseYear shouldBe Some(1969)
  }

  it should "expose itself as a deferred DetailEnricher resolving TMDB from the listing" in {
    client                       shouldBe a[services.cinemas.common.DetailEnricher]
    client.detailGroup           shouldBe "kino-alternatywy"
    client.defersTmdbResolution  shouldBe false
  }
}
