package services.identity

import models.{KinoMikro, KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.FilmTable.listing
import services.identity.measures.MeasuredListing
import services.identity.vocabulary.CatalogueId

/** What a TMDB-keyed feed's link is and how it is overruled ([[FeedLink]]): the one film its entries name, and the reasons given. */
class FeedLinkSpec extends AnyFlatSpec with Matchers {
  private val cineamo = CatalogueId("cineamo", "12697m")
  private def fed(venue: models.Cinema, id: String) = listing(venue, "Lauras Stern").copy(catalogueIds = Seq(CatalogueId("cineamo", id)))

  "the film a feed links" should "be the one film its entries name, and none where they name two or none" in {
    FeedLink.linkedFilm(Seq(fed(KinoMikro, "12697m"), fed(KinoMuza, "12697m"))) shouldBe Some(TmdbId(12697))
    FeedLink.linkedFilm(Seq(fed(KinoMikro, "12697m"), listing(KinoMuza, "Lauras Stern"))) shouldBe Some(TmdbId(12697))
    FeedLink.linkedFilm(Seq(fed(KinoMikro, "12697m"), fed(KinoMuza, "903746m"))) shouldBe None
    thePoint { FeedLink.linkedFilm(Seq(listing(KinoMuza, "Lauras Stern"))) shouldBe None }
  }

  "a copied original title" should "be told from one the venue bills" in {
    FeedLink.copiesAnotherTitle(MeasuredListing("Der Fremde", originalTitle = Some("The Stranger"))) shouldBe true
    FeedLink.copiesAnotherTitle(MeasuredListing("Der Fremde", originalTitle = Some("Der  Fremde"))) shouldBe false
    FeedLink.copiesAnotherTitle(MeasuredListing("Der Fremde", rawTitle = Some("The Stranger"), originalTitle = Some("The Stranger"))) shouldBe false
    thePoint { FeedLink.copiesAnotherTitle(MeasuredListing("Der Fremde")) shouldBe false }
  }

  "an overruled link's denial" should "say what overruled it: the title's rival, the venue's own fact, or the sources backing a rival" in {
    val prefix = "its feed's link (cineamo 12697m) overruled: "
    FeedLink(cineamo, TmdbId(12697), TmdbId(903746), FeedLink.TitledRival).denial shouldBe prefix + "its title names 903746 exactly and 12697 not at all"
    FeedLink(cineamo, TmdbId(12697), TmdbId(12697), sources = 0, venueFact = Some("year 2021")).denial shouldBe prefix + "the venue's own year 2021 contradicts it"
    FeedLink(cineamo, TmdbId(12697), TmdbId(903746), sources = 2).denial shouldBe prefix + "2 other source(s) back 903746"
    thePoint {
      FeedLink(cineamo, TmdbId(12697), TmdbId(903746), sources = 1, venues = 3).denial shouldBe
        prefix + "1 other source(s) back 903746, a current release, at 3 venues against an older film's link"
    }
  }

  "the venue's own fact a linked film contradicts" should "name another director, beside a year or a running time" in {
    val record = measures.Film("Lauras Stern", year = Some(2021), directors = Some(Seq("Thomas Heinemann")))
    FeedLink.contradiction(MeasuredListing("Lauras Stern", directors = Seq("Jean Renoir")), record) shouldBe Some("director Jean Renoir")
    FeedLink.contradiction(MeasuredListing("Lauras Stern", directors = Seq("Thomas Heinemann")), record) shouldBe None
  }
}
