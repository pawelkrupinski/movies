package services.identity

import models.{CinemaMovie, KinoApollo, Movie, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{SingleCountryNormalizer, VenuePageFacts}

/** [[VenueSlots.VenueRows]]: a venue's rows and every page they link, read together, so a slot's build reads nothing;
 *  and [[VenueSlots.filmPages]], decided over what was read. */
class VenueRowsSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val has        = "https://www.iluzjon.fn.org.pl/filmy/info/2457/lalka.html"
  private val kawalski   = "https://www.iluzjon.fn.org.pl/filmy/info/7917/lalka.html"
  private val hasRead      = SourceData(releaseYear = Some(1968), director = Seq("Wojciech Jerzy Has"))
  private val kawalskiRead = SourceData(releaseYear = Some(2026), director = Seq("Maciej Kawalski"))
  private def row(title: String, page: Option[String]) = CinemaMovie(Movie(title), KinoApollo, None, page, None, Nil, Nil, Nil)

  "A venue's rows" should "read each page they link once, trimmed, and no blank one" in {
    val asked = scala.collection.mutable.ListBuffer.empty[String]
    val facts: VenuePageFacts = (_, page) => { asked += page; Option.when(page == has)(hasRead) }
    val rows  = Seq(row("Lalka", Some(has)), row("Lalka 2D", Some(s" $has ")), row("Obcy", Some("  ")), row("Diuna", None),
      row("Lalka", Some(kawalski)))
    val read  = VenueSlots.VenueRows.read(KinoApollo, rows, normalizer, facts)
    asked.toSeq shouldBe Seq(has, kawalski)
    read.pages shouldBe Map(has -> hasRead)
    read.pageOf(rows(1)) shouldBe Some(hasRead)
    read.pageOf(rows(4)) shouldBe None   // read, and stating nothing
    read.pageOf(rows(3)) shouldBe None   // no page
    read.byKey.values.flatten.toSet shouldBe rows.toSet
  }

  "A title's pages" should "be kept apart only when what they state names two films" in {
    val rows = Seq(row("Lalka", Some(has)), row("Lalka", Some(kawalski)))
    def apart(pages: Map[String, SourceData]) = VenueSlots.filmPages(KinoApollo, rows, normalizer, VenueSlots.VenueRows(Map.empty, pages))
    apart(Map(has -> hasRead, kawalski -> kawalskiRead)) shouldBe Set(has, kawalski)
    apart(Map(has -> hasRead, kawalski -> hasRead)) shouldBe Set.empty     // one film under a page per date
    apart(Map(has -> hasRead)) shouldBe Set.empty                          // one page unread: nothing to tell apart
    VenueSlots.filmPages(KinoApollo, rows.take(1), normalizer, VenueSlots.VenueRows(Map.empty, Map(has -> hasRead, kawalski -> kawalskiRead))) shouldBe
      Set.empty                                                            // one page of the title
  }

  it should "be told apart by a year gap wider than production-to-release alone, or by credits sharing no one" in {
    val rows = Seq(row("Lalka", Some(has)), row("Lalka", Some(kawalski)))
    def apart(a: SourceData, b: SourceData) =
      VenueSlots.filmPages(KinoApollo, rows, normalizer, VenueSlots.VenueRows(Map.empty, Map(has -> a, kawalski -> b)))
    val same = Seq("Maciej Kawalski")
    val gap  = services.titles.YearWindow.ProductionToRelease
    apart(SourceData(releaseYear = Some(2000), director = same), SourceData(releaseYear = Some(2000 + gap), director = same)) shouldBe Set.empty
    apart(SourceData(releaseYear = Some(2000), director = same), SourceData(releaseYear = Some(2000 + gap + 1), director = same)) shouldBe Set(has, kawalski)
    apart(SourceData(releaseYear = Some(2000 + gap + 1), director = same), SourceData(releaseYear = Some(2000), director = same)) shouldBe Set(has, kawalski)
    apart(SourceData(releaseYear = Some(2000), director = same), SourceData(director = same)) shouldBe Set.empty
    apart(SourceData(director = same), SourceData(director = same)) shouldBe Set.empty
    apart(SourceData(releaseYear = Some(2000)), SourceData(releaseYear = Some(2000))) shouldBe Set.empty
    apart(SourceData(releaseYear = Some(2000), director = same), SourceData(releaseYear = Some(2000), director = Seq("Wojciech Jerzy Has"))) shouldBe
      Set(has, kawalski)
    apart(SourceData(releaseYear = Some(2000), director = same), SourceData(releaseYear = Some(2000), director = Seq("  "))) shouldBe Set.empty
  }

  "A key's rows" should "stand for them by the smallest row, whatever order the venue prints them in" in {
    val a = row("Lalka", None).copy(posterUrl = Some("https://x/a.jpg"))
    val b = row("Lalka", None).copy(posterUrl = Some("https://x/b.jpg"))
    val chosen = Seq(a, b).minBy(ProjectedListing.rowDigest)
    VenueSlots.first(KinoApollo, Seq(a, b), normalizer) shouldBe chosen
    VenueSlots.first(KinoApollo, Seq(b, a), normalizer) shouldBe chosen
  }
}
