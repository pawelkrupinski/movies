package services.identity

import models.{KinoMikro, KinoOaza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.FilmTable.{F, listing}
import services.identity.measures.{Listing, Scored}
import services.identity.vocabulary.CatalogueId

/** What a family's scope reads of its members' sources and IMDb's suggestions, off DE "Lauras Stern" (the recording
 *  42332112286 case of `IdentityResolverCasesSpec`): two venues billing it [2004] with the original title "Laura's Star"
 *  that Cineamo copied from the film it links (1), beside a namesake (2) whose original title is the same words. */
class FamilyScopeSpec extends AnyFlatSpec with Matchers {
  private val films = Seq(F(1, "Lauras Stern", 2004, "Piet De Rycker", 77, 2.4, original = Some("Laura's Star")),
    F(2, "Lauras Stern", 2021, "Joya Thome", 77, 2.6, original = Some("Laura's Star")))
  private def laura(venue: models.Cinema): Listing =
    listing(venue, "Lauras Stern", Some(2004), runtime = Some(77)).copy(originalTitle = Some("Laura's Star"), catalogueIds = Seq(CatalogueId("cineamo", "1m")))

  private val (mikro, oaza) = (laura(KinoMikro), laura(KinoOaza))
  private val family        = new StagedFamily(Seq(mikro, oaza), films)
  private val node          = family.node(mikro)
  private val scope         = family.stages.families.scopeOf(node)
  private def byFilm(scored: Seq[Scored]): Map[Int, Scored] = scored.map(s => s.candidate.tmdbId.value -> s).toMap

  // US "NT Live: Hamlet" (VenueBacking.corroborating): two venues of one listings site's entry page are that page's one claim,
  // and never a second venue's backing of the film the page dates.
  "A node's own score" should "not count the venue backing a film by the very page the node reads it off" in {
    val flicks = "https://www.flicks.co.uk/movie/lauras-stern/"
    val (one, other) = (laura(KinoMikro).copy(catalogueIds = Nil, page = Some(flicks)), laura(KinoOaza).copy(catalogueIds = Nil, page = Some(flicks)))
    val paged  = new StagedFamily(Seq(one, other), films)
    thePoint { byFilm(paged.stages.families.scopeOf(paged.node(one)).of(paged.node(one)))(1).number("venues.corroborating") shouldBe Some(0.0) }
  }

  it should "carry each film's place among IMDb's suggestions for its titles, alone and pooled" in {
    byFilm(scope.of(node)).view.mapValues(_.imdb).toMap shouldBe Map(1 -> Some(Scored.ImdbPlace(1, 2)), 2 -> Some(Scored.ImdbPlace(2, 2)))
    thePoint { byFilm(scope.pooled(Seq(node))).view.mapValues(_.imdb).toMap shouldBe Map(1 -> Some(Scored.ImdbPlace(1, 2)), 2 -> Some(Scored.ImdbPlace(2, 2))) }
  }

  "A cluster's pooled score" should "read a feed's copied original title as its linked film's alone, a node's own score as stated" in {
    byFilm(scope.of(node))(2).category("originalTitle") shouldBe Some("match")
    byFilm(scope.pooled(Seq(node))).view.mapValues(_.category("originalTitle")).toMap shouldBe Map(1 -> Some("match"), 2 -> None)
    thePoint { byFilm(scope.pooled(Seq(node)))(2).category("title") shouldBe Some("exact") }
  }

  // DE Kleines Theater am Weingarten's "Mystery-Vorfilm als Warm-up zu „Miles Davis – Birth of The Cool“" beside its own "MILES DAVIS: BIRTH OF THE COOL":
  // the quote names the film the venue also bills by itself, so the warm-up is no screening of it.
  "A member quoting the film its venue bills by itself" should "be no film, only when the quote runs mid-sentence at that venue and the bare billing carries no quote" in {
    val (own, warmUp) = ("MILES DAVIS: BIRTH OF THE COOL", "Mystery-Vorfilm als Warm-up zu „Miles Davis: Birth of The Cool“")
    def besides(billings: (models.Cinema, String)*): Seq[String] = {
      val listings = billings.map { case (venue, title) => listing(venue, title) }
      val staged   = new StagedFamily(listings, Seq(F(5, "Miles Davis: Birth of the Cool", 2019, "Stanley Nelson", 115, 3.0)))
      val nodes    = listings.map(staged.node)
      val members  = new NoFilmMembers(staged.stages.families.scopeOf(nodes.head), staged.stages.generation)
      members.besideItsScreening(nodes).map { case (node, why) => s"${node.evidence.rawTitle} -> $why" }
    }
    besides(KinoMikro -> warmUp, KinoMikro -> own) shouldBe Seq(s"$warmUp -> no film: it quotes the film its venue bills by itself as '$own'")
    besides(KinoMikro -> warmUp, KinoOaza -> own) shouldBe empty                                           // another venue's own billing
    besides(KinoMikro -> "„Miles Davis: Birth of The Cool“ Vorfilm", KinoMikro -> own) shouldBe empty        // a quote heading the billing names the evening's film
    besides(KinoMikro -> warmUp, KinoMikro -> "„MILES DAVIS: BIRTH OF THE COOL“") shouldBe empty              // a bare billing that quotes itself is a warm-up too
    thePoint { besides(KinoMikro -> warmUp, KinoMikro -> "Another Film") shouldBe empty }
  }

  "A node's denial of a film it has no evidence path to" should "be its own evidence against the film's record, and none from a bare billing" in {
    val lalka   = listing(KinoMikro, "Lalka", Some(1968), Some("Wojciech Has"), Some(159))
    val records = Seq(F(81315, "Lalka", 1968, "Wojciech Has", 159, 5.0))
    def denied(other: Listing) = {
      val staged = new StagedFamily(Seq(lalka, other), records)
      staged.stages.families.scoredOf(staged.node(other)) shouldBe empty                                  // no path to Lalka's record
      staged.stages.families.denies(staged.node(other), TmdbId(81315))
    }
    denied(listing(KinoOaza, "Coraline", Some(2009), Some("Henry Selick"), Some(100))) shouldBe true
    thePoint { denied(listing(KinoOaza, "Coraline")) shouldBe false }
  }

  // Families.denies' pin half: a curation pin saying a listing never is a film it has no evidence path to denies it,
  // though its bare billing states nothing against the record.
  it should "be a pin saying it never is that film, its billing bare" in {
    val lalka    = listing(KinoMikro, "Lalka", Some(1968), Some("Wojciech Has"), Some(159))
    val coraline = listing(KinoOaza, "Coraline")
    val never    = vocabulary.Pin(Seq(coraline.key), vocabulary.PinClaim.NeverFilm(TmdbId(81315)), "fixture", "not Has's Lalka",
      java.time.Instant.EPOCH)
    val staged   = new StagedFamily(Seq(lalka, coraline), Seq(F(81315, "Lalka", 1968, "Wojciech Has", 159, 5.0)), pins = Seq(never))
    staged.stages.families.scoredOf(staged.node(coraline)) shouldBe empty                                  // no path to Lalka's record
    thePoint { staged.stages.families.denies(staged.node(coraline), TmdbId(81315)) shouldBe true }
  }
}
