package services.identity

import models.{KinoMikro, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable.{F, listing}
import services.identity.measures.Listing
import services.identity.vocabulary.CatalogueId

/** A film only the title a feed copied names, never the billed title ([[CopiedTitleDenial]]). */
class CopiedTitleDenialSpec extends AnyFlatSpec with Matchers {
  private def denialsOf(listings: Seq[Listing], films: Seq[F]): Map[Int, Option[String]] = {
    val family = new StagedFamily(listings, films)
    val node   = family.node(listings.head)
    family.stages.families.scopeOf(node).of(node).map(s => s.candidate.tmdbId.value -> s.denial.map(_.why)).toMap
  }
  private def copied(why: Option[String]) = why.exists(_.startsWith("named only by the title its feed"))

  // DE Mathäser's "Rodychi (UKRAJINA CINEMA)": Cineamo links Chereshnya's "Родичі" (1658840m) and copies its English title "Kin", which
  // took Baker's 2018 "Kin".
  private val rodychiFilms = Seq(F(1658840, "Родичі", 2023, "Chereshnya", 90, 2.0, alternatives = Seq("Kin")), F(500, "Kin", 2018, "Baker", 103, 5.0))
  private def rodychi(year: Option[Int] = None) =
    listing(KinoMikro, "Rodychi (UKRAJINA CINEMA)", year, runtime = Some(90)).copy(originalTitle = Some("Kin"), catalogueIds = Seq(CatalogueId("cineamo", "1658840m")))

  "A namesake only the title a feed copied names" should "be denied, the film the feed links never" in {
    val denials = denialsOf(Seq(rodychi()), rodychiFilms)
    copied(denials(500)) shouldBe true
    denials(1658840) shouldBe None
  }

  it should "be denied no more when the venue's own year is the namesake's" in {
    // DE "Tabaluga und Leo": a year the listing states that the film shares makes the two one film under two records
    copied(denialsOf(Seq(rodychi(Some(2018))), rodychiFilms)(500)) shouldBe false
  }

  // "Madoka Magica - The Movie: Rebellion" on a page feed whose copy shares nothing with the billing: the copy names the record (its original title), and the record shares two of the billing's words
  private val madokaFilms = Seq(F(600, "Mahou Shoujo Madoka Magica the Movie (Part 3): The Story of the Rebellion", 2013, "Akiyuki Shinbo", 116, 3.0, original = Some("Hangyaku no Monogatari")))
  private val madoka = listing(Multikino, "Madoka Magica - The Movie: Rebellion", runtime = Some(116))
    .copy(originalTitle = Some("Hangyaku no Monogatari"), page = Some("https://www.kinoheld.de/film/madoka"))

  "A page feed's copy" should "deny no record that shares two words with the billing" in {
    copied(denialsOf(Seq(madoka), madokaFilms)(600)) shouldBe false
  }

  it should "deny a record sharing only one word with the billing" in {
    // DE Cinecitta's "Über Unterbiberger - Vom Woid in die Welt" took "Oktober 1917 – Zehn Tage, die die Welt erschütterten" on one shared word
    val oktober = listing(Multikino, "Über Unterbiberger - Vom Woid in die Welt", runtime = Some(100))
      .copy(originalTitle = Some("Oktyabr"), page = Some("https://www.kinoheld.de/film/x"))
    val films = Seq(F(700, "Oktober 1917 – Zehn Tage, die die Welt erschütterten", 1927, "Eisenstein", 100, 3.0, original = Some("Oktyabr")))
    copied(denialsOf(Seq(oktober), films)(700)) shouldBe true
  }
}
