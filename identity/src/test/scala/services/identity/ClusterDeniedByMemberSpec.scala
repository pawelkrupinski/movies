package services.identity

import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import FilmTable.{F, listing}

/** [[ClusterDecisionFacts]]' TMDB lean is of a film NO member of the cluster denies: one member's own facts ruling a
 *  film out (Multikino's "Tatarak" dated 1931 against the 2009 film) withdraw it for the whole cluster, though another
 *  member alone leans to it. Hand mutants: `deniedByMember = false`, and the lean's `&& !deniedByMember(..)` dropped, both fail the
 *  first case. The vote's `filterNot(deniedByMember)` is NOT redundant: the pooled scoring denies a film only when a member's own
 *  SCORING does (`FamilyScope.deniedByAMember`), and a member whose own scoring never reached the film still denies it by its
 *  evidence against the film's record (`Families.denies`' fold) -- the second case, which the mutant dropping the filter fails. */
class ClusterDeniedByMemberSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer

  "A cluster whose member's facts rule a film out" should "lean to and vote for none of it, though another member leans to it" in {
    val films = Seq(F(1, "Tatarak", 2009, "Andrzej Wajda", 85, 1))
    val bare   = listing(KinoMuza, "Tatarak")
    val dated  = listing(Multikino, "Tatarak", Some(1931))
    val r = IdentityResolver.resolve(Seq(bare, dated), new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)
    val a = r.decisionOf(bare.key)
    withClue(a.render)((a.leaning, a.candidate) shouldBe ((None, None)))
  }

  it should "vote for no film that a member whose own scoring never reached it denies by its evidence" in {
    // generated corpus, seed 21: "Oficjalna premiera: Samson i Dalila" (1954) reaches no pooled film of its own, yet its year
    // rules out the 2026 film its cluster's other listings pooled -- the vote must not name that film
    val corpus = GeneratedIdentityCorpus.generate(21L, normalizer)
    val weights = IdentityCalibration.fromResource("services/identity/test-calibration.json").get
    val r = IdentityResolver.resolveWith(corpus.listings, corpus.lookups, normalizer, weights, IdentityResolver.Mutation.None)
    val premiere = corpus.listings.filter(_.rawTitle.startsWith("Oficjalna premiera: Samson i Dalila"))
    withClue(premiere.map(listing => r.decisionOf(listing.key).render).mkString("\n"))(
      (premiere.nonEmpty, premiere.map(listing => r.decisionOf(listing.key).candidate).distinct) shouldBe ((true, Seq(None))))
  }
}
