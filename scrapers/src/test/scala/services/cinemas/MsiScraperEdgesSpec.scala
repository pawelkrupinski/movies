package services.cinemas

import java.time.YearMonth

import clients.tools.FixtureFile
import models.KinoZamekSzczecin
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.MsiScraper

/** Mutation-targeted edges of [[MsiScraper]], each replaying a recorded MSI month page with one value cut or edited:
 *  a block of a skin that states no title, a title cleaned to nothing, a relative booking link, a skin's heading
 *  holding a second " - ", the `RepertoireEvents` entries that carry only a poster, only a synopsis or only a cut
 *  excerpt, the JS escapes of a name and a description, and a production line naming two title parts. Lives in
 *  `services.cinemas` to reach the package-private `MsiScraper`. */
class MsiScraperEdgesSpec extends AnyFlatSpec with Matchers {

  private val Base    = "https://bilety.zamek.szczecin.pl"
  private val Zamek   = FixtureFile.read("test/resources/fixtures/msi-production/bilety.zamek.szczecin.pl/MSI/mvc/pl.8781cb26")
  private val Max     = FixtureFile.read("test/resources/fixtures/kino-max-swiebodzin/repertuar.maxkino.eu/MSI/mvc/pl.8781cb26")
  private val Sapik   = FixtureFile.read("test/resources/fixtures/kino-wolnosc-szczecinek/bilety.sapik.pl/MSI/mvc/pl.462fe369")
  private val Kijow   = FixtureFile.read("test/resources/fixtures/08-06-2026/kupbilet.kijow.pl/MSI/mvc/pl.2d84502a")
  private val AsIs: String => (String, List[String]) = raw => (raw.trim, Nil)

  private def parse(html: String, month: Int, base: String = Base, clean: String => (String, List[String]) = AsIs) =
    MsiScraper.parseMonthWithYear(html, YearMonth.of(2026, month), base, clean)

  "MsiScraper.parseMonthWithYear" should "read every skin's recorded page, then none of it once the block's title is gone" in {
    parse(Zamek, 6) should not be empty
    parse(Max, 6) should not be empty
    parse(Sapik, 9) should not be empty
    parse(Kijow, 6) should not be empty

    parse(Zamek.replace("movies-movie__single__title", "movies-movie__single__ttl"), 6) shouldBe empty
    parse(Max.replace("title=\"", "ttl=\""), 6) shouldBe empty
    parse(Sapik.replace("media-heading", "media-hdg"), 9) shouldBe empty
    parse(Kijow.replace("<h2>", "<h3>").replace("</h2>", "</h3>"), 6) shouldBe empty
  }

  it should "cut the timeline skin's title after the FIRST ' - ' of its heading, the lead-in date's" in {
    val edited = Kijow.replace("Drzewo magii 2D DUBBING</h2>", "Drzewo magii - 2D DUBBING</h2>")
    val titles = parse(edited, 6).map(_.title).toSet
    titles should contain("Drzewo magii - 2D DUBBING")
    titles should not contain "2D DUBBING"
  }

  it should "emit no slot for a block whose title the cinema's cleaning reduces to nothing" in {
    val all     = parse(Zamek, 6)
    val dropped = all.head.rawTitle
    val kept    = parse(Zamek, 6, clean = raw => if raw == dropped then ("", Nil) else (raw.trim, Nil))
    all.count(_.rawTitle == dropped) should be > 0
    kept.count(_.rawTitle == dropped) shouldBe 0
    kept.size shouldBe all.count(_.rawTitle != dropped)
  }

  it should "carry no booking link for a relative href under an empty base, and the absolute one under a real base" in {
    parse(Zamek, 6, base = "").map(_.booking).toSet shouldBe Set(None)
    parse(Zamek, 6).flatMap(_.booking).head should startWith("https://bilety.zamek.szczecin.pl/MSI/Default.aspx?event_id=")
  }

  private val FirstName = "Film Pierwszy"

  /** The recorded page with its first `RepertoireEvents` entry's poster id and Description (or none) replaced. */
  private def metaOf(posterId: Int, description: Option[String], name: String = FirstName): Option[MsiScraper.FilmMeta] = {
    val start = Zamek.indexOf("{ 'Id': 35090")
    val end   = Zamek.indexOf('}', start) + 1
    val entry = s"{ 'Id': 35090, 'Name': '$name', 'PosterId': '$posterId'" + description.fold("")(d => s", 'Description': '$d'") + " }"
    MsiScraper.metaByName(Zamek.substring(0, start) + entry + Zamek.substring(end), Base).get(name.replace("\\'", "'"))
  }

  "MsiScraper.metaByName" should "keep an entry that names only a poster, with no synopsis conjured for the missing Description" in {
    val meta = metaOf(1723, None).get
    meta.posterUrl shouldBe Some("https://bilety.zamek.szczecin.pl/MSI/ImageData.ashx?id=1723&mode=thumb")
    meta.synopsis shouldBe None
    meta.synopsisExcerpt shouldBe None
  }

  it should "keep an entry that states only a whole synopsis, and one that states only a cut excerpt" in {
    val whole = metaOf(0, Some("Jesienią w Weronie zebrały się gwiazdy opery.")).get
    whole.posterUrl shouldBe None
    whole.synopsis shouldBe Some("Jesienią w Weronie zebrały się gwiazdy opery.")
    whole.synopsisExcerpt shouldBe None

    val cut = metaOf(0, Some("Jesienią w Weronie zebrały się gwiazdy opery,...")).get
    cut.posterUrl shouldBe None
    cut.synopsis shouldBe None
    cut.synopsisExcerpt shouldBe Some("Jesienią w Weronie zebrały się gwiazdy opery,")
  }

  it should "leave out an entry that yields nothing" in {
    metaOf(0, None) shouldBe None
    metaOf(0, Some("")) shouldBe None
  }

  it should "undo the JS escapes of a name and a description" in {
    val meta = metaOf(0, Some("""O\'Neil said \"hi\" at a\/b and c\\d"""), name = """L\'Avventura""").get
    meta.synopsis shouldBe Some("""O'Neil said "hi" at a/b and c\d""")
  }

  "MsiScraper.parseDescriptionProduction" should "keep every title part before the last comma, and count countries off the end only" in {
    MsiScraper.parseDescriptionProduction("(Foo, Bar, USA 1990, 90’)") shouldBe ((Some(1990), Some("Foo, Bar")))
    MsiScraper.parseDescriptionProduction("(Foo, Bar, USA, Japonia 1990, 90’)") shouldBe ((Some(1990), Some("Foo, Bar")))
  }

  "MsiScraper.toMovies" should "take the first non-empty director among a title's slots, not an empty one" in {
    val first = parse(Zamek, 6).head
    val bare  = first.copy(meta = MsiScraper.FilmMeta())
    val named = first.copy(meta = MsiScraper.FilmMeta(director = Seq("Luigi Antonini")), dateTime = first.dateTime.plusDays(1))
    val movies = MsiScraper.toMovies(Seq(bare, named), KinoZamekSzczecin)
    movies.map(_.director) shouldBe Seq(Seq("Luigi Antonini"))
  }
}
