package services.identity

import models.{KinoBulgarska, KinoMikro, KinoMuza, KinoOaza, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.CatalogueId
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** The cannot-links two nodes' sources draw ([[SourceCannotLinks]]), read off resolver decisions: how a cluster was joined. */
class SourceCannotLinksSpec extends AnyFlatSpec with Matchers {
  import FilmTable.{F, listing}
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private def fed(l: Listing, id: String) = l.copy(catalogueIds = Seq(CatalogueId("cineamo", id)))

  // DE Neues Arena's "IN THE MOOD FOR LOVE", Cineamo-linked to a 31-minute 2015 short (646676m), is Wong Kar-wai's film
  // beside Kino im DFF's 843m: its own year, director and running time rate the link's film below the other's, so the two
  // links keep nothing apart and the title joins them.
  private val films = Seq(F(843, "In the Mood for Love", 2000, "Wong Kar-wai", 98, 20.0),
    F(646676, "In the Mood for Love", 2015, "Someone Else", 31, 1.0))

  "Two feed links to two namesakes, one of them its own evidence rates below the other's" should "not keep the two apart: the title joins them" in {
    val short = fed(listing(Multikino, "IN THE MOOD FOR LOVE", Some(2000), Some("Wong Kar-wai"), Some(98)), "646676m")
    val wong  = fed(listing(KinoMuza, "IN THE MOOD FOR LOVE"), "843m")
    val r     = IdentityResolver.resolve(Seq(short, wong), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    thePoint {
      r.decisionOf(short.key).explanation.exists(_.contains("joined by same-title")) shouldBe true
    }
  }

  private def sourceLinks(family: StagedFamily) = {
    val stages = family.stages
    new SourceCannotLinks(stages.scoring, stages.families, stages.links, new ListingCannotLinks(stages.scoring, stages.families, stages.links))
  }

  // DE kinoheld: Kaminwerk's "Teenie Fasching" on Schweikart's "Fasching" (1939) -- the page's original title and director are that
  // record's, copied onto it -- beside the venues Cineamo links to the 2001 "Teenie Fasching" (10m): a cluster pooling them
  // would veto the linked film for every member (DE Bambi's "De Gaulle Zeit des Widerstands", recording 528).
  private val fasching = Seq(F(10, "Teenie Fasching", 2001, "Anna Beispiel", 95, 5.0), F(11, "Fasching", 1939, "Hans Schweikart", 90, 1.0))
  private val linkedFasching = fed(listing(KinoMikro, "Teenie Fasching"), "10m")
  private val reusedFasching = listing(KinoBulgarska, "Teenie Fasching", None, Some("Hans Schweikart"))
    .copy(originalTitle = Some("Fasching"), page = Some("https://www.kinoheld.de/film/teenie-fasching"))

  "A page reusing another record's facts" should "deny the film a feed links to its namesake, unless either already holds a film of its own" in {
    val family = new StagedFamily(Seq(linkedFasching, reusedFasching), fasching)
    val (linked, other, film) = (family.node(linkedFasching), family.node(reusedFasching), TmdbId(10))
    def denied(linkedFilm: Option[TmdbId], otherFilm: Option[TmdbId]) = sourceLinks(family).reusedPageDeniesLink(linked, other, linkedFilm, otherFilm)
    denied(None, None) shouldBe true
    denied(Some(film), None) shouldBe true
    denied(Some(TmdbId(11)), None) shouldBe false
    denied(None, Some(TmdbId(11))) shouldBe false
    sourceLinks(family).reusedPageDeniesLink(other, linked, None, None) shouldBe false
    // a page denying the link by its own dated billing is no reused page: its facts are its own
    val dated  = listing(KinoBulgarska, "Teenie Fasching", Some(1990))
    val datedFamily = new StagedFamily(Seq(linkedFasching, dated), fasching)
    datedFamily.stages.families.denies(datedFamily.node(dated), film) shouldBe true
    thePoint { sourceLinks(datedFamily).reusedPageDeniesLink(datedFamily.node(linkedFasching), datedFamily.node(dated), None, None) shouldBe false }
  }

  // DE Mal seh'n Kino's "THE THING WITH FEATHERS" {Anja Oelofse} carries the credit kinoheld copied from Oelofse's 24-minute short of
  // that title, and is Southern's film beside the one the cluster holds (McCary's 2026): a copied credit with no year or running
  // time beside it is no statement of the billing's own; one the billing's year fits too names the short it is.
  private val feathers = Seq(F(1, "The Thing with Feathers", 2026, "Dave McCary", 100, 5.0), F(2, "The Thing with Feathers", 2023, "Anja Oelofse", 24, 1.0))

  "A credit against the film the other node holds" should "deny it only as the node's own statement: a decided credit, or one its year or running time backs" in {
    def denies(year: Option[Int], runtime: Option[Int], nodeFilm: Option[TmdbId] = None, held: Option[TmdbId] = Some(TmdbId(1)),
               page: Option[String] = Some("https://www.kinoheld.de/film/the-thing-with-feathers")) = {
      val credited = listing(KinoBulgarska, "THE THING WITH FEATHERS", year, Some("Anja Oelofse"), runtime).copy(page = page)
      val family   = new StagedFamily(Seq(credited), feathers)
      sourceLinks(family).creditDeniesHeld(family.node(credited), held, nodeFilm)
    }
    denies(None, None) shouldBe false
    denies(None, None, page = None) shouldBe true                       // the venue's own page states its credit
    denies(Some(2023), None) shouldBe true
    denies(None, Some(24)) shouldBe true
    denies(Some(2023), None, nodeFilm = Some(TmdbId(2))) shouldBe false
    denies(Some(2023), None, held = None) shouldBe false
    thePoint { denies(Some(2023), None, held = Some(TmdbId(2))) shouldBe false }
  }

  it should "be kept apart whichever of the two the family lists first: the edge reads the pair either way round" in {
    val family = new StagedFamily(Seq(linkedFasching, reusedFasching), fasching)
    val edges  = new ConstraintEdges(family.stages.scoring, family.stages.families, family.stages.links, family.stages.ablation)
    val (linked, other) = (family.node(linkedFasching), family.node(reusedFasching))
    def reasons(members: Seq[services.identity.measures.EvidenceNode]) = edges.of(members, _ => None).filterNot(_.must).map(_.reason)
    reasons(Seq(linked, other)) should contain(ConstraintEdges.ReusedPageApart)
    thePoint { reasons(Seq(other, linked)) should contain(ConstraintEdges.ReusedPageApart) }
  }

  // DE "Eternity" (KeptOverruledApartSpec): Caligari's kept kinoheld listing of Freyne's film never joins the bare "Eternity" Cineamo links
  // to it once the title's present sources (Zazie's, kinoheld's, crediting Meures) overrule that link.
  "A kept listing" should "keep apart from a node whose feed link the present sources overrule, and from no other" in {
    val linked = Seq(KinoMikro, KinoMuza, KinoBulgarska).map(v => fed(listing(v, "Eternity", Some(2025)), "1259102m")).take(2)
    val kept   = ListingRetention.kept(listing(KinoOaza, "Eternity", Some(2025), Some("David Freyne"), Some(114)).copy(page = Some("https://www.kinoheld.de/film/eternity")))
    val keptLinked = ListingRetention.kept(fed(listing(KinoBulgarska, "Eternity", Some(2025), None, Some(97)), "1259102m"))
    val family = new StagedFamily(linked ++ Eternities.ofMeures ++ Seq(kept, keptLinked), Eternities.films)
    val (keptNode, linkedNode, meuresNode, keptLinkedNode) = (family.node(kept), family.node(linked.head), family.node(Eternities.ofMeures.head), family.node(keptLinked))
    sourceLinks(family).keptBesideOverruled(keptNode, linkedNode) shouldBe true
    sourceLinks(family).keptBesideOverruled(keptNode, meuresNode) shouldBe false
    sourceLinks(family).keptBesideOverruled(keptNode, keptNode) shouldBe false
    keptLinkedNode.listings.map(_.isKept).distinct shouldBe Seq(true)
    sourceLinks(family).keptBesideOverruled(keptNode, keptLinkedNode) shouldBe false                // a kept node is no overruled link's keeper-beside
    family.stages.families.scopeOf(keptLinkedNode).overruled(keptLinkedNode) should not be empty                    // though its feed link is overruled alike
    thePoint { sourceLinks(family).keptBesideOverruled(meuresNode, linkedNode) shouldBe false }
  }

  "The edges between two same-titled nodes" should "leave out the title link a pin of each to another film refuses" in {
    val (first, second) = (listing(KinoMikro, "Lalka"), listing(KinoOaza, "Lalka"))
    val films = Seq(F(1, "Lalka", 2026, "Maciej Kawalski", 151), F(2, "Lalka", 1968, "Wojciech Has", 159))
    def mustReasons(pins: Seq[services.identity.vocabulary.Pin]) = {
      val staged = new StagedFamily(Seq(first, second), films, pins = pins)
      val edges  = new ConstraintEdges(staged.stages.scoring, staged.stages.families, staged.stages.links, staged.stages.ablation)
      edges.of(Seq(first, second).map(staged.node), _ => None).filter(_.must).map(_.reason)
    }
    def pinned(listed: Listing, film: Int) = services.identity.vocabulary.Pin(Seq(listed.key), services.identity.vocabulary.PinClaim.IsFilm(TmdbId(film)), "spec", "a pin", java.time.Instant.EPOCH)
    mustReasons(Nil) should contain(ConstraintEdges.SameTitle)
    thePoint { mustReasons(Seq(pinned(first, 1), pinned(second, 2))) should not contain ConstraintEdges.SameTitle }
  }
}
