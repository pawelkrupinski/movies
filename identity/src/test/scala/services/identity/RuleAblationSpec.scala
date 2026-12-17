package services.identity

import services.identity.vocabulary.RuleId
import models.{KinoApollo, Multikino, Rialto}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import services.identity.measures.Listing
import tools.ThePoint.thePoint

/** A rule the ablation harness switches off stops deciding, and the next rule in line decides instead. */
class RuleAblationSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  import FilmTable.{F, listing}

  private val lynch = Seq(F(1018, "Mulholland Drive", 2001, "David Lynch", 146), F(2, "Mulholland Falls", 1996, "Lee Tamahori", 107, 4))
  private def resolve(listings: Seq[Listing], films: Seq[F] = lynch, off: Set[String] = Set.empty) =
    IdentityResolver.resolve(listings, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned, off)

  /** The credited Mulholland Drive listing, and the one acceptance rule that takes it. */
  private def creditedAndAccepted() = {
    val credited = listing(Rialto, "Mulholland Drive", Some(2001), Some("David Lynch"), Some(146))
    val accepted = resolve(Seq(credited)).decisionOf(credited.key).trace.rulesOf(credited.key).filter(_.value.startsWith("accept:"))
    accepted should have size 1
    (credited, accepted)
  }

  "a rule name" should "switch off that rule alone, or a family of them by a trailing *" in {
    val ablation = RuleAblation(Set("veto:a-b", "accept:c*"))
    thePoint {
      ablation.disables(RuleId("veto:a-b")) shouldBe true
      ablation.disables(RuleId("veto:a-b-c")) shouldBe false
      ablation.disables(RuleId("accept:c-d")) shouldBe true
      RuleAblation.None.disables(RuleId("veto:a-b")) shouldBe false
    }
  }

  // The switches are the resolve's value, not its thread's: a resolve of regions side by side on a pool's threads
  // (`Regions.inOrder`) reads them on every one, and a resolve beside it on the same thread reads none of them.
  "an ablated resolve" should "switch its rules off on every region thread, and leave a resolve beside it alone" in {
    val (credited, accepted) = creditedAndAccepted()
    val lookups = new FilmTable(lynch, normalizer)
    val ablated = Regions.inOrder(Seq(credited, credited), threads = 2)(listing =>
      IdentityResolver.resolve(Seq(listing), lookups, normalizer, ResolveInputs.Unpinned, accepted.toSet.map(_.value)))
    thePoint {
      ablated.foreach(resolution => resolution.decisionOf(credited.key).trace.rulesOf(credited.key) should not contain accepted.head)
      resolve(Seq(credited)).decisionOf(credited.key).trace.rulesOf(credited.key) should contain (accepted.head)
    }
  }

  "a veto switched off" should "no longer deny the film it vetoed" in {
    val wrongDirector = listing(Multikino, "Mulholland Drive", Some(1961), Some("Lee Tamahori"), Some(62))
    val vetoes = resolve(Seq(wrongDirector), lynch.take(1)).decisionOf(wrongDirector.key).trace.rulesOf(wrongDirector.key).filter(_.value.startsWith("veto:"))
    vetoes should not be empty
    val ablated = resolve(Seq(wrongDirector), lynch.take(1), vetoes.toSet.map(_.value)).decisionOf(wrongDirector.key)
    thePoint {
      withClue(ablated.render)(ablated.trace.rulesOf(wrongDirector.key).filter(vetoes.contains) shouldBe empty)
    }
  }

  "an acceptance rule switched off" should "leave the listing to the next rule" in {
    val (credited, accepted) = creditedAndAccepted()
    val ablated = resolve(Seq(credited), off = accepted.toSet.map(_.value)).decisionOf(credited.key)
    thePoint {
      withClue(ablated.render)(ablated.trace.rulesOf(credited.key) should not contain accepted.head)
    }
  }

  "a must-link switched off" should "no longer join two listings by it" in {
    val credited = listing(Rialto, "Mulholland Drive", Some(2001), Some("David Lynch"), Some(146))
    val bare     = listing(KinoApollo, "Mulholland Drive")
    resolve(Seq(credited, bare)).decisionOf(bare.key).trace.rulesOf(bare.key) should contain ("join:same-film")
    val ablated = resolve(Seq(credited, bare), off = Set("join:same-film")).decisionOf(bare.key)
    thePoint {
      withClue(ablated.render)(ablated.trace.rulesOf(bare.key) should not contain "join:same-film")
    }
  }
}
