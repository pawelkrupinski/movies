package services.identity

import models.{Helios, KinoMuza, KinoPalacowe, Kinoteka}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.FilmTable.{F, listing}
import services.identity.measures.Listing
import services.identity.vocabulary.ScreeningDays
import services.titles.TitleNormalizer

class ListingCannotLinksSpec extends AnyFlatSpec with Matchers {
  private val normalizer = TitleNormalizer.forCountry(models.Country.UnitedKingdom)
  private val day        = java.time.LocalDate.of(2026, 11, 15)
  private def on(l: Listing): Listing = l.copy(screenings = ScreeningDays.of(Seq(day)))
  private val films = Seq(F(6646, "Treasure Island", 1950, "Byron Haskin", 96, 8.0))

  // UK "League of Legends Worlds 26 | Finals in Cinema" (FilmlessEventGroupingSpec): one event's billings whatever minutes each venue books
  // it for, beside last year's final and unrelated billings.
  private val worlds26     = on(listing(KinoMuza, "League of Legends Worlds 26 | Finals in Cinema", runtime = Some(420)))
  private val worlds26Alike = on(listing(KinoPalacowe, "League Of Legends Worlds 26 - Finals In Cinema", runtime = Some(300)))
  private val worlds25     = on(listing(Kinoteka, "League of Legends Worlds 2025 | Finals in Cinema", runtime = Some(300)))
  private val panto        = on(listing(Helios, "CBeebies Panto 2026: Treasure Island", runtime = Some(60)))
  private val all          = Seq(worlds26, worlds26Alike, worlds25, panto)
  private val family       = new StagedFamily(all, films, normalizer = normalizer)
  private val links        = new ListingCannotLinks(family.stages.scoring, family.stages.families, family.stages.links)
  private val nodes        = all.map(family.node)

  "Two nodes billing an event" should "name it alike only when the event's names agree" in {
    links.sameEventName(nodes(0), nodes(1)) shouldBe true
    links.sameEventName(nodes(0), nodes(2)) shouldBe true      // an earlier edition is named alike, and told apart by its own facts
    thePoint { links.sameEventName(nodes(0), nodes(3)) shouldBe false }
  }

  "Two billings of one film-less event" should "be one event, their own facts agreeing, and keep no learned runtime cut between them" in {
    links.oneEvent(nodes(0), nodes(1)) shouldBe true
    links.of(nodes(0), nodes(1)) shouldBe None
    links.oneEvent(nodes(0), nodes(2)) shouldBe false          // another edition
    links.oneEvent(nodes(0), nodes(3)) shouldBe false          // another event
    thePoint { links.of(nodes(0), nodes(2)).isDefined shouldBe true }
  }

  // The same event's two billings, each naming a different director, or years more than one apart: facts a film would be told by, so
  // the learned runtime cut applies to them as to any two listings.
  "Two billings of one film-less event" should "keep the learned runtime cut when one fact tells them apart" in {
    def billed(director: Option[String], year: Option[Int], venue: models.Cinema, minutes: Int) =
      on(listing(venue, "League of Legends Worlds 26 | Finals in Cinema", year, director, Some(minutes)))
    def cut(a: Listing, b: Listing) = {
      val staged = new StagedFamily(Seq(a, b), films, normalizer = normalizer)
      val pair   = new ListingCannotLinks(staged.stages.scoring, staged.stages.families, staged.stages.links)
      (pair.oneEvent(staged.node(a), staged.node(b)), pair.of(staged.node(a), staged.node(b)).isDefined)
    }
    cut(billed(None, None, KinoMuza, 420), billed(None, None, KinoPalacowe, 300)) shouldBe ((true, false))
    cut(billed(Some("Ann Lee"), None, KinoMuza, 420), billed(Some("Bo Chan"), None, KinoPalacowe, 300)) shouldBe ((true, true))
    cut(billed(None, Some(2025), KinoMuza, 420), billed(None, Some(2026), KinoPalacowe, 300)) shouldBe ((true, false))   // a year apart is one season's two
    thePoint { cut(billed(None, Some(2024), KinoMuza, 420), billed(None, Some(2026), KinoPalacowe, 300)) shouldBe ((true, true)) }
  }

  // The same, by the years their titles bracket (`titleYear.delta`, relayFactsApart): two apart tell them apart, one is a
  // season's two.
  it should "keep the learned runtime cut when the years their titles bracket are more than one apart" in {
    def billed(year: Int, venue: models.Cinema, minutes: Int) =
      on(listing(venue, s"League of Legends Worlds 26 | Finals in Cinema ($year)", runtime = Some(minutes)))
    def cut(a: Listing, b: Listing) = {
      val staged = new StagedFamily(Seq(a, b), films, normalizer = normalizer)
      val pair   = new ListingCannotLinks(staged.stages.scoring, staged.stages.families, staged.stages.links)
      (pair.oneEvent(staged.node(a), staged.node(b)), pair.of(staged.node(a), staged.node(b)).isDefined)
    }
    cut(billed(1998, KinoMuza, 420), billed(1997, KinoPalacowe, 300)) shouldBe ((true, false))
    thePoint { cut(billed(1999, KinoMuza, 420), billed(1997, KinoPalacowe, 300)) shouldBe ((true, true)) }
  }
}
