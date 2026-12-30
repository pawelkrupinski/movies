package services.identity

import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import FilmTable.{F, listing}

/** [[ClusterDecisionFacts]]' TMDB lean is of a film NO member of the cluster denies: one member's own facts ruling a
 *  film out (Multikino's "Tatarak" dated 1931 against the 2009 film) withdraw it for the whole cluster, though another
 *  member alone leans to it. Hand mutants: `deniedByMember = false`, and the lean's `&& !deniedByMember(..)` dropped, both fail it.
 *  (The vote's `filterNot(deniedByMember)` is not killed here: the pooled scoring already denies a film any member's own
 *  scoring denies -- `FamilyScope.deniedByAMember` -- so it is redundant unless a member's pool lacks the film.) */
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
}
