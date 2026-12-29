package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Candidate, Evidence, EvidenceNode, Film, Listing, MeasuredListing, Measure, Scored}
import services.identity.measures.Measure.{Category, Number}
import ratchets.testsupport.ThePoint.thePoint
import services.identity.vocabulary.{FilmCast, ListingDating, ListedCast, ResolverEdge, TitleDecorations}

/** The facts of its own by which a node corroborates the film it took, and where a bare node's take is refused for a
 *  namesake the family evidences more ([[Corroboration]]). */
class CorroborationSpec extends AnyFlatSpec with Matchers {
  private val (film, namesake) = (TmdbId(1), TmdbId(2))

  private def node(listing: Listing): EvidenceNode = new EvidenceNode(Evidence.of(listing, None, TitleDecorations.None), Seq(listing))
  private def hen(venue: models.Cinema = models.KinoMuza): Listing = FilmTable.listing(venue, "Hen")
  private def scored(id: TmdbId, measures: (String, Measure)*): Scored =
    PlainScored(Candidate(id, Film("Hen", year = Some(2023))), 0.5, measures.toMap, denial = None, MeasuredListing("Hen"), rank = None)
  private val noFeed: EvidenceNode => Option[TmdbId] = _ => None
  private def facts(of: EvidenceNode, own: Scored, rivals: Scored*): Seq[String] = Corroboration.facts(of, own, own +: rivals, noFeed)
  private def named(id: TmdbId, delta: Double) = scored(id, "title" -> Category("exact"), "runtime.delta" -> Number(delta))

  "a node's own facts" should "name the year, director and season it agrees on, and the feed id that links it" in {
    val henNode = node(hen())
    facts(henNode, scored(film)) shouldBe empty
    facts(henNode, scored(film, "year.distance" -> Number(0))) shouldBe Seq("year")
    facts(henNode, scored(film, "director" -> Category("different"))) shouldBe empty
    facts(henNode, scored(film).copy(seasonProduction = true)) shouldBe Seq("season")
    Corroboration.facts(henNode, scored(film), Seq(scored(film)), _ => Some(film)) shouldBe Seq("feed id")
    Corroboration.facts(henNode, scored(film), Seq(scored(film)), _ => Some(namesake)) shouldBe empty
  }

  it should "count the runtime only within the band, and no namesake the runtime fits as well" in {
    val henNode = node(hen())
    val own     = scored(film, "runtime.delta" -> Number(4))
    facts(henNode, scored(film, "runtime.delta" -> Number(40))) shouldBe empty
    facts(henNode, own) shouldBe Seq("runtime")
    // a namesake the title names alike that the runtime fits too (within the band, or a LONGER slot) tells nothing apart
    facts(henNode, own, named(namesake, -3)) shouldBe empty
    facts(henNode, own, named(namesake, 50)) shouldBe empty
    facts(henNode, own, named(namesake, -50)) shouldBe Seq("runtime")
    // a rival the title does not name, or the film itself under another entry, is no namesake
    facts(henNode, own, scored(namesake, "title" -> Category("none"), "runtime.delta" -> Number(-3))) shouldBe Seq("runtime")
    facts(henNode, own, named(film, -3)) shouldBe Seq("runtime")
  }

  it should "count an original title only when a listing publishes one of its own, not its title restated" in {
    val agreeing = scored(film, "originalTitle" -> Category("match"))
    facts(node(hen().copy(originalTitle = Some("Kura"))), agreeing) shouldBe Seq("original title")
    facts(node(hen().copy(originalTitle = Some("Hen"))), agreeing) shouldBe empty
    facts(node(hen().copy(originalTitle = None)), agreeing) shouldBe empty
  }

  it should "count the cast the venue lists as the film's, and no namesake it names as well" in {
    val cast      = Seq("Gong Li", "He Saifei", "Ma Jingwu")
    val listed    = hen().copy(listedCast = ListedCast.of(Seq("Gong Li, He Saifei, Ma Jingwu")))
    val withCast  = scored(film).copy(candidate = Candidate(film, Film("Hen", cast = FilmCast.of(cast))))
    val sameCast  = scored(namesake, "title" -> Category("exact")).copy(candidate = Candidate(namesake, Film("Hen", cast = FilmCast.of(cast))))
    val otherCast = scored(namesake, "title" -> Category("exact")).copy(candidate = Candidate(namesake, Film("Hen", cast = FilmCast.of(Seq("A One", "B Two", "C Three")))))
    facts(node(listed), withCast) shouldBe Seq("cast")
    facts(node(hen()), withCast) shouldBe empty
    facts(node(listed), withCast, sameCast) shouldBe empty
    facts(node(listed), withCast, otherCast) shouldBe Seq("cast")
  }

  "the support of a film" should "count the nodes taking it on a fact of their own, and the one film a takeless cluster's facts name" in {
    val (a, b, c) = (node(hen(models.KinoMuza)), node(hen(models.Multikino)), node(hen(models.Cinema.all.head)))
    val facted    = scored(film, "title" -> Category("exact"), "year.distance" -> Number(0))
    val bare      = scored(film, "title" -> Category("exact"))
    val byNode    = Map(a.id -> Seq(facted), b.id -> Seq(bare), c.id -> Seq(facted))
    // a cluster taking the film counts its corroborated nodes; one taking none stands, by each node, for its one corroborated film
    Corroboration.support(Seq(Seq(a, b), Seq(c)), cluster => Option.when(cluster.contains(a))(film), n => byNode(n.id), noFeed) shouldBe Map(film -> 2)
    Corroboration.support(Seq(Seq(a, b)), _ => None, n => byNode(n.id), noFeed) shouldBe Map(film -> 1)
    // two films its facts corroborate tell the namesakes apart no better than its title
    val both = Map(a.id -> Seq(facted, facted.copy(candidate = Candidate(namesake, Film("Hen")))))
    Corroboration.support(Seq(Seq(a)), _ => None, n => both(n.id), noFeed) shouldBe empty
  }

  "a bare node's take" should "be refused for a namesake the family evidences more, unless a corroborated node vouches for it" in {
    val (a, c, d) = (node(hen(models.KinoMuza)), node(hen(models.Multikino)), node(hen(models.Cinema.all.head)))
    val takes     = Seq(scored(film, "title" -> Category("exact")), scored(namesake, "title" -> Category("exact")))
    val facted    = Seq(scored(film, "title" -> Category("exact"), "year.distance" -> Number(0)))
    val byNode    = Map(a.id -> facted, c.id -> facted.map(_.copy(measures = Map("title" -> Category("exact")))), d.id -> takes)
    val support   = Map(film -> 0, namesake -> 2)
    def refused(edges: ResolverEdge*) = Corroboration.refused(Seq(a, c, d), film, n => byNode(n.id), noFeed, edges, support).map(_._1.id)
    refused() shouldBe Seq(d.id)
    // a feed's catalogue id vouches for it through a corroborated node; a same-title link does not reach a disputed one
    refused(ResolverEdge(a.id, d.id, must = true, tier = 0, reason = ConstraintEdges.SameCatalogueId)) shouldBe empty
    refused(ResolverEdge(a.id, d.id, must = true, tier = 0, reason = ConstraintEdges.SameTitle)) shouldBe Seq(d.id)
    // the bare node c, billed under the title a corroborated node bills, is vouched for, and vouches for what its id links
    refused(ResolverEdge(c.id, d.id, must = true, tier = 0, reason = ConstraintEdges.SameCatalogueId)) shouldBe empty
    Corroboration.refused(Seq(a, c, d), film, n => byNode(n.id), noFeed, Nil, Map.empty) shouldBe empty
  }

  it should "be refused for the house's relay of the work it bills bare, in the season it screens in, and not for another season's" in {
    val (a, d)  = (node(hen(models.KinoMuza)), node(hen(models.Multikino)))
    val bare    = MeasuredListing("Romeo and Juliet", dating = ListingDating(screeningsSeason = Some(2026), screenedSeason = Some(2026)))
    def relay(title: String) = PlainScored(Candidate(namesake, Film(title)), 0.5, Map("title" -> Category("none")), denial = None, bare, rank = None)
    val facted  = Seq(scored(film, "year.distance" -> Number(0)))
    def refused(rival: Scored) =
      Corroboration.refused(Seq(a, d), film, n => if n.id == a.id then facted else Seq(scored(film), rival), noFeed, Nil, Map(film -> 0, namesake -> 2)).map(_._1.id)
    thePoint {
      (refused(relay("Royal Ballet & Opera 2026/27: Romeo and Juliet")), refused(relay("Royal Ballet & Opera 2024/25: Romeo and Juliet"))) shouldBe ((Seq(d.id), Nil))
    }
  }
}
