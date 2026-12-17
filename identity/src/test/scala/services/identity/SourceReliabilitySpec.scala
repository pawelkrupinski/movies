package services.identity

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.SourceReliability.{Fact, Trust}
import services.identity.vocabulary.{CatalogueId, CatalogueSources}
import services.identity.measures.SourceReliability
import tools.ThePoint.thePoint

/** The one model of how far each source of a listing's facts is trusted ([[SourceReliability]]): every source a rule
 *  for every fact, with its reason; each listing's facts recognised as the right source's. */
class SourceReliabilitySpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val own = listing(KinoMuza, "To The Bone", year = Some(2014), director = Some("Erin Li"))

  "Every source" should "say how far each fact it states is trusted, and why" in {
    thePoint {
      (SourceReliability.Venue +: SourceReliability.Others).foreach { source =>
        Fact.values.foreach(fact => withClue(s"${source.name} ${fact}") { source.rules(fact).why should not be empty })
      }
      Fact.values.foreach(SourceReliability.Venue.trust(_) shouldBe Trust.Decide)
    }
  }

  it should "let no feed decide a film: its link and the facts it copies only support one, its poster and text are none" in {
    thePoint {
      SourceReliability.Others.foreach { source =>
        withClue(source.name) {
          Seq(Fact.Year, Fact.Directors, Fact.Runtime, Fact.OriginalTitle).map(source.trust) should contain only Trust.Support
          Seq(Trust.Support, Trust.StandsUnlessContradicted) should contain (source.trust(Fact.Link))
          Seq(Fact.Poster, Fact.Names).map(source.trust) should contain only Trust.Ignore
        }
      }
    }
  }

  it should "let only the Indy venues' link stand unless the venue's own facts contradict it, and no feed's link decide alone" in {
    thePoint {
      SourceReliability.Others.filter(_.trust(Fact.Link) == Trust.StandsUnlessContradicted) shouldBe Seq(SourceReliability.Indy)
      SourceReliability.linkStandsUnlessContradicted(CatalogueId(CatalogueSources.Indy, "771")) shouldBe true
      SourceReliability.linkStandsUnlessContradicted(CatalogueId(CatalogueSources.Cineamo, "9695m")) shouldBe false
      SourceReliability.linkDecides(CatalogueId(CatalogueSources.Indy, "771")) shouldBe false
    }
  }

  "A listing's facts" should "be the source's that linked it — by its id, its page, or a listings site's entry read" in {
    SourceReliability.factsOf(own) shouldBe SourceReliability.Venue
    SourceReliability.factsOf(own.copy(catalogueIds = Seq(CatalogueId("webedia", "227420")))) shouldBe SourceReliability.Webedia
    SourceReliability.factsOf(own.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "9695m")))) shouldBe SourceReliability.Cineamo
    SourceReliability.factsOf(own.copy(page = Some("https://www.kinoprogramm.com/kinofilm/to-the-bone-1"))) shouldBe SourceReliability.Kinoprogramm
    SourceReliability.factsOf(own.copy(page = Some("https://www.kinoheld.de/film/to-the-bone"))) shouldBe SourceReliability.Kinoheld
    // a box office's own id, a ticketing platform's page: the venue's own
    SourceReliability.factsOf(own.copy(catalogueIds = Seq(CatalogueId("letterboxd", "to-the-bone")),
      page = Some("https://www.bilety24.pl/kino/776-crash"))) shouldBe SourceReliability.Venue
    // Flicks' film page: its facts once read off it, the day card's before
    val flicks = own.copy(page = Some("https://www.flicks.us/movie/to-the-bone/"))
    thePoint {
      SourceReliability.factsOf(flicks) shouldBe SourceReliability.Venue
      SourceReliability.factsOf(flicks.copy(pageFacts = true)) shouldBe SourceReliability.Flicks
      SourceReliability.venueOnly(flicks) shouldBe false
      SourceReliability.venueOnly(own) shouldBe true
    }
  }

  "A feed's id" should "name its TMDB film when the feed is TMDB-keyed, and decide nothing alone" in {
    val linked = own.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "9695m")))
    SourceReliability.tmdbLinked(linked) shouldBe Some(CatalogueId(CatalogueSources.Cineamo, "9695m") -> 9695)
    SourceReliability.tmdbLinked(own.copy(catalogueIds = Seq(CatalogueId("webedia", "227420")))) shouldBe None
    // an Indy venue's operator's pick: TMDB's own number
    val indy = own.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Indy, "771")))
    thePoint {
      SourceReliability.tmdbLinked(indy) shouldBe Some(CatalogueId(CatalogueSources.Indy, "771") -> 771)
      SourceReliability.factsOf(indy) shouldBe SourceReliability.Indy
      SourceReliability.linkDecides(CatalogueId("webedia", "227420")) shouldBe false
      SourceReliability.linkDecides(CatalogueId("letterboxd", "to-the-bone")) shouldBe true
    }
  }

  "A listing stated at one trust" should "keep the facts its source states so, and only those" in {
    val fed = own.copy(catalogueIds = Seq(CatalogueId("webedia", "227420")), runtime = Some(8))
    SourceReliability.stated(own, Trust.Decide) should be theSameInstanceAs own
    val decided = SourceReliability.stated(fed, Trust.Decide)
    thePoint {
      (decided.year, decided.directors, decided.runtime) shouldBe ((None, Nil, None))
      SourceReliability.stated(fed, Trust.Support) should be theSameInstanceAs fed
    }
  }
}
