package services.cinemas.pl

import clients.tools.{FixtureFile, ScriptedByUrlHttpFetch}
import models.McswElektrowniaCinema
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.ScrapeHorizon
import services.cinemas.pl.McswElektrowniaCinemaClient.{TitleParts, parseDayPage, parseTitle}

import java.time.LocalDate
import java.util.concurrent.CopyOnWriteArrayList
import scala.jdk.CollectionConverters.*

/** Mutation-targeted edges of [[McswElektrowniaCinemaClient]]: the recorded 13-06-2026 day page with a poster or a title
 *  cut, a week of which only the first day answers, and the venue's own composite titles read for what each
 *  part states. */
class McswElektrowniaParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val Page = FixtureFile.read("test/resources/fixtures/mcsw-elektrownia/kino.mcswelektrownia.pl/MSI/mvc/pl.119152b5")
  private val Day  = LocalDate.of(2026, 6, 13)
  private val KPop = "K- POPOWE ŁOWCZYNIE DEMONÓW"

  private def slotsOf(html: String) = parseDayPage(html, Day)

  "A day page" should "give each film its poster, trimmed, from the venue's own image route only" in {
    slotsOf(Page).find(_.displayTitle == KPop).value.posterUrl shouldBe Some("https://kino.mcswelektrownia.pl/MSI/ImageData.ashx?id=1317&mode=thumb")
    val padded = Page.replace("""src="/MSI/ImageData.ashx?id=1317&mode=thumb"""", """src=" /MSI/ImageData.ashx?id=1317&mode=thumb """")
    slotsOf(padded).find(_.displayTitle == KPop).value.posterUrl shouldBe Some("https://kino.mcswelektrownia.pl/MSI/ImageData.ashx?id=1317&mode=thumb")
    val foreign = Page.replace("""src="/MSI/ImageData.ashx?id=1317""", """src="/MSI/Themes/ImageData.ashx?id=1317""")
    slotsOf(foreign).find(_.displayTitle == KPop).value.posterUrl shouldBe None
  }

  it should "skip a block with no title, and keep the others" in {
    val untitled = Page.replaceFirst("""class="movies-movie__single__title"""", """class="movies-movie__single__name"""")
    val before   = slotsOf(Page).map(_.displayTitle).distinct
    val after    = slotsOf(untitled).map(_.displayTitle).distinct
    after shouldBe before.filterNot(_ == KPop)
    all(slotsOf(untitled).map(_.displayTitle)) should not be empty
  }

  // ── the week's walk ─────────────────────────────────────────────────────────────────────────────────────────────

  "McswElektrowniaCinemaClient.fetch" should "count a day whose page cannot be read as blank, and stop after the blank run" in {
    val asked = new CopyOnWriteArrayList[String]()
    val http = new ScriptedByUrlHttpFetch(url => {
      asked.add(url)
      if url == McswElektrowniaCinemaClient.dayUrl(Day) then Page else throw new java.io.IOException("503")
    })
    new McswElektrowniaCinemaClient(http, McswElektrowniaCinema, Day).fetch() should not be empty
    asked.asScala.toSeq shouldBe (0 to ScrapeHorizon.MaxEmptyDays).map(n => McswElektrowniaCinemaClient.dayUrl(Day.plusDays(n.toLong)))
  }

  // ── what a composite title states ───────────────────────────────────────────────────────────────────────────────

  "A composite title" should "keep the age of a film whose title carries a bracketed note" in {
    parseTitle("DKF - ZAWIEŚCIE CZERWONE LATARNIE, dramat,od 15 lat (kopia cyfrowa 4K, z cyklu Mądrość Wschodu – filmowe medytacje)                     1991T2D722") shouldBe
      TitleParts("DKF - ZAWIEŚCIE CZERWONE LATARNIE", Some(1991), Nil, Seq("dramat"), Some("15"), List("2D", "NAP"))
  }

  it should "take no genre from a segment that names one genre and an unknown word" in {
    parseTitle("FILM, Polska, dramat nieznany, od 12 lat KS N 2026D2D1").genres shouldBe Nil
    parseTitle("FILM, Polska, dramat obyczajowy, od 12 lat KS N 2026D2D1").genres shouldBe Seq("dramat", "obyczajowy")
  }

  it should "date the production only inside the years the cinema has existed" in {
    def year(code: String) = parseTitle(s"FILM, Polska, dramat, od 12 lat KS N $code").year
    year("1887D2D1") shouldBe None
    year("1888D2D1") shouldBe Some(1888)
    year("2100D2D1") shouldBe Some(2100)
    year("2101D2D1") shouldBe None
  }

  it should "end the title at a lower-case segment it does not know, and at a segment of digits" in {
    parseTitle("SZTUKA, reż. David Bickerstaff, dramat").title shouldBe "SZTUKA"
    parseTitle("MAGIA, 1984, Polska, dramat, od 12 lat KS N 2026D2D1").title shouldBe "MAGIA"
  }

  it should "keep a capitalised segment of which any slash-part is unknown with the title, not one of known parts only" in {
    parseTitle("FILM, DRAMAT/XYZ, od 12 lat KS N 2026D2D1").title shouldBe "FILM, DRAMAT/XYZ"
    parseTitle("FILM, DRAMAT/KOMEDIA, od 12 lat KS N 2026D2D1").title shouldBe "FILM"
  }

  it should "leave a dash tail with an unknown part in the title, and skip an empty part of a known one" in {
    parseTitle("TYTUŁ-dramat/XYZ").title shouldBe "TYTUŁ-dramat/XYZ"
    parseTitle("OBCY-kryminał//Francja/15lat N, KS 2025T2D10184") shouldBe
      TitleParts("OBCY", Some(2025), Seq("Francja"), Seq("kryminał"), Some("15"), List("2D", "NAP"))
  }
}
