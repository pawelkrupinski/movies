package services.identity

import models.{CinemaCityChain, Helios, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Evidence, EvidenceNode, Listing}
import services.identity.vocabulary.{ListingDating, TitleDecorations}
import services.movies.SingleCountryNormalizer

/** A listing scored against its family's pool, where the venue says no country to veto a namesake by. */
class ListingScoringSpec extends AnyFlatSpec with Matchers {
  import FilmTable.{F, listing}

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val films = Seq(F(1321666, "Lalka", 2026, "Maciej Kawalski", 151), F(81315, "Lalka", 1968, "Wojciech Has", 159, releaseCountries = Some("US")))

  private def decided(listed: Listing) =
    IdentityResolver.resolve(Seq(listed), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned).decisionOf(listed.key).film

  "a venue of no country" should "take the film its facts name, no namesake vetoed by a release the country never saw" in {
    EvidenceNode.countryOf(CinemaCityChain) shouldBe None
    EvidenceNode.countryOf(Helios) shouldBe Some("PL")
    decided(listing(CinemaCityChain, "Lalka", Some(2026), Some("Maciej Kawalski"))) shouldBe Some(TmdbId(1321666))
    decided(listing(CinemaCityChain, "Lalka", Some(1968), Some("Wojciech Has"))) shouldBe Some(TmdbId(81315))
  }

  "a scored listing's subject" should "reach no film beyond its searches, but those its walk, its title and its feed name, when given nothing else" in {
    val evidence = Evidence("Lalka", "Lalka", "Lalka", None, Nil, None, None)
    (evidence.countries, evidence.decorations, evidence.searchTitle, evidence.properTitle, evidence.dating, evidence.certificate) shouldBe
      (Nil, TitleDecorations.None, None, None, ListingDating.Undated, None)
    val subject = ListingScoring.Subject(evidence.measured, "Cinema City", "Cinema City", None,
      ranks = Map(TmdbId(1) -> 0), walked = Set(TmdbId(2)), shared = Set(TmdbId(3)))
    (subject.suggested, subject.directedBy, subject.imdbTitles, subject.linked, subject.copiedFrom) shouldBe (Set.empty, Set.empty, Map.empty, Set.empty, Set.empty)
  }

  // UK The Garden Cinema's "The Assassin + Q&A" searched "Q&A" and stood Q & A (1990) beside Hou Hsiao-hsien's film (prod 2026-11-01):
  // a film the billing names only by the event it joins is a rival no rule takes.
  "A film named only by the event the billing joins" should "stay untaken, the film the billing names first never" in {
    val billed = listing(Helios, "The Assassin + Q&A")
    val staged = new StagedFamily(Seq(billed), Seq(F(1, "The Assassin", 2015, "Hou Hsiao-hsien", 105, 5.0), F(2, "Q & A", 1990, "Sidney Lumet", 132, 3.0)), normalizer = normalizer)
    val scored = staged.stages.families.scopeOf(staged.node(billed)).of(staged.node(billed)).map(s => s.candidate.tmdbId.value -> s.untaken).toMap
    scored.get(1) shouldBe Some(None)
    scored.get(2) shouldBe Some(Some(services.identity.measures.Scored.EventNamed))
  }

  it should "stay untaken only beside no denial of its own" in {
    val billed = listing(Helios, "The Assassin + Q&A", Some(2015), Some("Hou Hsiao-hsien"), Some(105))
    val staged = new StagedFamily(Seq(billed), Seq(F(1, "The Assassin", 2015, "Hou Hsiao-hsien", 105, 5.0), F(2, "Q & A", 1990, "Sidney Lumet", 132, 3.0)), normalizer = normalizer)
    val qa     = staged.stages.families.scopeOf(staged.node(billed)).of(staged.node(billed)).find(_.candidate.tmdbId == TmdbId(2))
    qa.map(_.untaken) shouldBe Some(None)
  }
}
