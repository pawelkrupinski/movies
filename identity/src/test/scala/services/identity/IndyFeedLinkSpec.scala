package services.identity

import models.{Helios, KinoApollo, KinoMikro, KinoMuza, KinoOaza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Listing, Resolution}
import services.identity.vocabulary.{CatalogueId, CatalogueSources}
import services.movies.SingleCountryNormalizer
import tools.ThePoint.thePoint

/** The UK Indy venues' TMDB link ([[measures.SourceReliability.Trust.StandsUnlessContradicted]], the owner, 2026-12-06):
 *  it stands against rivals other sources back, and falls only to the venue's own facts — a year, a director or a
 *  running time against the linked film — or a title naming another film exactly ([[FeedLinkOverrule]]). Cineamo's link,
 *  a plain Support, is still overruled by two sources backing a rival. */
class IndyFeedLinkSpec extends AnyFlatSpec with Matchers {
  import FilmTable.{F, listing}
  private val normalizer = SingleCountryNormalizer.titleNormalizer

  private def shipped(listings: Seq[Listing], films: Seq[F]): Resolution =
    IdentityResolver.resolve(listings, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
  private def fed(l: Listing, source: String, id: String) = l.copy(catalogueIds = Seq(CatalogueId(source, id)))
  private def indy(l: Listing, film: Int) = fed(l, CatalogueSources.Indy, film.toString)
  private def rendered(r: Resolution, listings: Seq[Listing]) = listings.map(l => r.decisionOf(l.key).render).distinct.mkString("\n")
  private def overruled(r: Resolution, l: Listing) = r.decisionOf(l.key).explanation.exists(_.contains("overruled"))

  // DE "Karla" (IdentityResolverCasesSpec): two sources state the 2025 film's year and director; the operator's pick is the 2006 one.
  private val karlaFilms  = Seq(F(9695, "Karla", 2006, "Joel Bender", 99, 2.102), F(1480424, "Karla", 2025, "Christina Tournatzés", 104, 1.7239))
  private def karlaStated(venue: models.Cinema) = listing(venue, "Karla", Some(2025), Some("Christina Tournatzés"), Some(104))
  private val karlaOthers = Seq(KinoMuza, Helios, Multikino).map(v => fed(karlaStated(v), "webedia", "1000023315")) :+
    karlaStated(KinoApollo).copy(page = Some("https://www.kinoheld.de/film/karla-68660bfe987df"))

  "An Indy venue's TMDB link" should "stand though two other sources back a rival the title names" in {
    val linked = Seq(KinoMikro, KinoOaza).map(v => indy(listing(v, "Karla", runtime = Some(99)), 9695))
    val r = shipped(linked ++ karlaOthers, karlaFilms)
    thePoint {
      withClue(rendered(r, linked ++ karlaOthers)) {
        linked.exists(overruled(r, _)) shouldBe false
        linked.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(9695))
      }
    }
  }

  it should "be overruled by the venue's own year against the linked film" in {
    val linked = Seq(KinoMikro, KinoOaza).map(v => indy(listing(v, "Karla (2025)"), 9695))
    val r = shipped(linked ++ karlaOthers, karlaFilms)
    thePoint {
      withClue(rendered(r, linked ++ karlaOthers)) {
        r.decisionOf(linked.head.key).explanation.exists(line => line.contains("indy 9695 links 9695, overruled") && line.contains("the venue's own year")) shouldBe true
        linked.map(l => r.decisionOf(l.key).film).distinct.filter(_.contains(9695)) shouldBe empty
      }
    }
  }

  "A Cineamo link" should "still be overruled by two other sources backing a rival" in {
    val linked = Seq(KinoMikro, KinoOaza).map(v => fed(listing(v, "Karla", runtime = Some(99)), "cineamo", "9695m"))
    val r = shipped(linked ++ karlaOthers, karlaFilms)
    thePoint {
      withClue(rendered(r, linked ++ karlaOthers))(linked.map(l => r.decisionOf(l.key).film).distinct shouldBe Seq(Some(1480424)))
    }
  }

  // UK Grosvenor Cinema Glasgow's "Nuisance Bear" [89′], the mirror 2026-12-06: Indy links 865342, Osio Vanden and
  // Weisman's 2021 short (its release date the listing's upper bound, their names copied), while the venue states the
  // 89 minutes of their 2026 feature, 1595210, which prod serves — the one wrong link in 499 against prod's takes.
  private val bearFilms = Seq(F(865342, "Nuisance Bear", 2021, "Jack Weisman", 14, 0.6), F(1595210, "Nuisance Bear", 2026, "Jack Weisman", 90, 3.1))
  private def grosvenor(runtime: Option[Int]) =
    indy(listing(KinoMikro, "Nuisance Bear", director = Some("Jack Weisman"), runtime = runtime).copy(yearUpperBound = Some(2021)), 865342)
  private val bearOthers = Seq(KinoMuza, Helios).map(v => listing(v, "Nuisance Bear", runtime = Some(89))) :+
    listing(Multikino, "Nuisance Bear", Some(2026), runtime = Some(90))

  "Nuisance Bear's Indy link to the 2021 short" should "be overruled by the venue's own feature-length running time" in {
    thePoint {
      Seq(Seq(grosvenor(Some(89))), grosvenor(Some(89)) +: bearOthers).foreach { listings =>
        val r = shipped(listings, bearFilms)
        withClue(rendered(r, listings)) {
          r.decisionOf(listings.head.key).explanation.exists(line => line.contains("indy 865342 links 865342, overruled") && line.contains("running time")) shouldBe true
          r.decisionOf(listings.head.key).film should not be Some(865342)
        }
      }
    }
  }

  it should "stand where the venue states nothing against it: a link to a short that the venue's facts never contradict" in {
    val listings = grosvenor(None) +: bearOthers
    val r = shipped(listings, bearFilms)
    thePoint {
      withClue(rendered(r, listings))(overruled(r, listings.head) shouldBe false)
    }
  }
}
