package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.ListingKey
import ratchets.testsupport.ThePoint.thePoint

/** The convergence leg's flip check: a listing's served take, recorded at every step, flips when it goes back to a film
 *  it left, changes more than once, or changes where none of its deciding inputs did — and only then. */
class TakeFlipsSpec extends AnyFlatSpec with Matchers {
  private val stranger = ListingKey.Published("Riverside Theatre Woodbridge", "The Stranger", None, Nil)
  private val other    = ListingKey.Published("Riverside Theatre Woodbridge", "Wicked", None, Nil)
  private val third    = ListingKey.Published("Riverside Theatre Woodbridge", "Nosferatu", None, Nil)
  private val fourth   = ListingKey.Published("Riverside Theatre Woodbridge", "Hamnet", None, Nil)
  private val fifth    = ListingKey.Published("Riverside Theatre Woodbridge", "Hamnet (2025)", None, Nil)
  private def own(id: Int)       = TakeFlips.Served(s"tmdb:$id", "OwnMatch: own match")
  private def corrected(id: Int) = TakeFlips.Served(s"tmdb:$id", "Corrected: the posters name it")

  /** One replay: each step's takes, each listing's inputs moved where `moved` names it. */
  private def replay(steps: (String, Map[ListingKey, TakeFlips.Served], Set[ListingKey])*): TakeFlips = {
    val flips = new TakeFlips
    steps.foreach { case (step, takes, moved) => flips.record(step, takes, moved) }
    flips
  }

  "a take moved once by an input that changed" should "be no flip" in {
    replay(("1 boot", Map(stranger -> own(1429348)), Set.empty), ("2 answer", Map(stranger -> corrected(848791)), Set(stranger)),
      ("3 scrape", Map(stranger -> corrected(848791)), Set.empty)).flips shouldBe empty
  }

  "a take going back to a film it left" should "flip, naming every take with its step and path" in {
    val flips = replay(("1 boot", Map(stranger -> corrected(848791), other -> own(1)), Set.empty),
      ("2 scrape", Map(stranger -> own(1429348), other -> own(1)), Set(stranger, other)),
      ("3 answer", Map(stranger -> corrected(848791), other -> own(1)), Set(stranger, other))).flips
    flips.map(_.key) shouldBe Seq(stranger)
    flips.head.films shouldBe "tmdb:848791 -> tmdb:1429348 -> tmdb:848791"
    flips.head.reasons shouldBe Seq("back to a film it left")
    flips.head.line should include("[2 scrape: OwnMatch: own match]")
  }

  "a take changing twice" should "flip" in {
    replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 answer", Map(stranger -> own(2)), Set(stranger)),
      ("3 answer", Map(stranger -> own(3)), Set(stranger))).flips.map(_.reasons) shouldBe Seq(Seq("moved between films 2 times"))
  }

  "a take lost while answers were missing and found again, or a first take of no film" should "be no flip" in {
    replay(("1 boot", Map(stranger -> own(1429348), other -> TakeFlips.Served("none", "BelowThreshold")), Set.empty),
      ("2 fill", Map(stranger -> TakeFlips.Served("none", "NoEvidence", pending = true), other -> own(1)), Set(stranger, other)),
      ("3 answer", Map(stranger -> own(1429348), other -> own(2)), Set(stranger, other))).flips shouldBe empty
  }

  // The review of 58ea51d22 (2026-10-30): a none counted alike whatever it was left the check blind to a take dropping out
  // and back at any step where some answer, anywhere, was filed.
  "a take dropped to no film with nothing pending and given back" should "flip: it left the film and went back" in {
    val flips = replay(("1 boot", Map(stranger -> own(1429348)), Set.empty),
      ("2 fill", Map(stranger -> TakeFlips.Served("none", "BelowThreshold")), Set(stranger)),
      ("3 answer", Map(stranger -> own(1429348)), Set(stranger))).flips
    flips.map(_.reasons) shouldBe Seq(Seq("back to a film it left"))
    flips.head.films shouldBe "tmdb:1429348 -> none -> tmdb:1429348"
  }

  "no film given up and found again, a film between" should "be no flip: none is no film it left" in {
    replay(("1 boot", Map(stranger -> TakeFlips.Served("none", "BelowThreshold")), Set.empty),
      ("2 answer", Map(stranger -> own(1)), Set(stranger)),
      ("3 gone", Map(stranger -> TakeFlips.Served("none", "BelowThreshold")), Set(stranger))).flips shouldBe empty
  }

  "a take changing where none of its inputs did" should "flip, even once: an interim take a pending correction overrides" in {
    val flips = replay(("1 boot", Map(stranger -> own(1429348)), Set.empty), ("2 re-apply", Map(stranger -> corrected(848791)), Set.empty)).flips
    flips.map(_.reasons) shouldBe Seq(Seq("changed with its inputs unchanged at 2 re-apply"))
    flips.head.line should include("inputs unchanged")
  }

  "a listing's first take, and a step it is not served at" should "be no change" in {
    replay(("1 boot", Map(other -> own(1)), Set.empty), ("2 scrape", Map(stranger -> own(2), other -> own(1)), Set.empty),
      ("3 gone", Map(other -> own(1)), Set.empty), ("4 re-apply", Map(stranger -> own(2), other -> own(1)), Set.empty)).flips shouldBe empty
  }

  "a take served Pending at a step none of its inputs moved" should "be no change: no film YET is no take" in {
    replay(("1 boot", Map(stranger -> own(1429348)), Set.empty),
      ("2 deploy", Map(stranger -> TakeFlips.Served("none", "BelowThreshold", pending = true)), Set.empty),
      ("3 re-apply", Map(stranger -> own(1429348)), Set(stranger))).flips shouldBe empty
  }

  // Step 6 (the owner, 2026-10-31): a Pending take is the decision on the inputs as they stand -- a film or none -- served
  // provisionally, never a previous take. Provisional, it is no take: UK flicks.co.uk "Rose (2023)" serves the parade's
  // hit while the parade's record is pending, and Oplev's film once the record denies the parade.
  private def provisional(id: Int) = TakeFlips.Served(s"tmdb:$id", "OwnMatch: own match", pending = true)

  "a provisional film served while an answer was pending, between two decided takes of one film" should "be no flip" in {
    replay(("1 boot", Map(stranger -> own(901251)), Set.empty),
      ("2 fill", Map(stranger -> provisional(1069112)), Set(stranger)),
      ("3 answer", Map(stranger -> own(901251)), Set(stranger))).flips shouldBe empty
  }

  "a provisional take decided as it stood, at a step none of its inputs moved" should "be no change" in {
    replay(("1 boot", Map(stranger -> provisional(1069112)), Set.empty),
      ("2 re-apply", Map(stranger -> own(1069112)), Set.empty)).flips shouldBe empty
  }

  "a take left for a provisional film that is then decided, and given back" should "flip: the decided film was left" in {
    val flips = replay(("1 boot", Map(stranger -> own(1)), Set.empty),
      ("2 fill", Map(stranger -> provisional(2)), Set(stranger)),
      ("3 answer", Map(stranger -> own(2)), Set(stranger)),
      ("4 scrape", Map(stranger -> own(1)), Set(stranger))).flips
    flips.map(_.reasons) shouldBe Seq(Seq("back to a film it left"))
    flips.head.films shouldBe "tmdb:1 -> tmdb:2 -> tmdb:2 -> tmdb:1"
  }

  // R1, no temporary wrong resolves (the owner, 2026-12-04): a listing waiting on an answer keeps the film it had or takes
  // none; any other film, provisional or decided, is a take the full data would not make
  "a wait with no film decided at a step none of its inputs moved" should "be no flip: the wait ended" in {
    replay(("1 boot", Map(stranger -> TakeFlips.Served("none", "Pending", pending = true)), Set.empty),
      ("2 re-apply", Map(stranger -> own(1)), Set.empty)).flips shouldBe empty
  }

  private val byAnswers: String => Boolean = !_.contains("scrape")

  "a take served while an answer was missing" should "be the full data's film, the film before it, or none" in {
    val takes = replay(("1 boot", Map(stranger -> TakeFlips.Served("none", "Pending", pending = true), other -> own(1)), Set.empty),
      ("2 fill", Map(stranger -> provisional(2), other -> provisional(1)), Set(stranger, other)),
      ("3 answer", Map(stranger -> own(3), other -> own(1)), Set(stranger, other)))
    takes.wrongTakes(Map(stranger -> "tmdb:3", other -> "tmdb:1"), byAnswers).map(_.line) shouldBe Seq(
      "Riverside Theatre Woodbridge | The Stranger: none [1 boot: Pending] -> tmdb:2 [2 fill: OwnMatch: own match] (Pending); the full data takes tmdb:3")
    replay(("1 boot", Map(stranger -> TakeFlips.Served("none", "Pending", pending = true)), Set.empty), ("2 fill", Map(stranger -> provisional(3)), Set(stranger)),
      ("3 fill", Map(stranger -> TakeFlips.Served("none", "Pending", pending = true)), Set(stranger)), ("4 answer", Map(stranger -> own(3)), Set(stranger)))
      .wrongTakes(Map(stranger -> "tmdb:3"), byAnswers) shouldBe empty
    takes.wrongTakes(Map(stranger -> "tmdb:3", other -> "tmdb:4"), byAnswers).map(w => (w.key, w.before.map(_.step))).toSet shouldBe
      Set(stranger -> Some("1 boot"), other -> None)
    replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 fill", Map(stranger -> TakeFlips.Served("none", "Pending", pending = true)), Set(stranger)),
      ("3 fill", Map(stranger -> provisional(1)), Set(stranger)), ("4 answer", Map(stranger -> own(3)), Set(stranger)))
      .wrongTakes(Map(stranger -> "tmdb:3"), byAnswers).map(_.take.step) shouldBe Seq("1 boot")
  }

  "a decided take a listing's arrival put to wait" should "be the population's, though answers decide the next" in {
    replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 scrape", Map(stranger -> TakeFlips.Served("none", "Pending", pending = true)), Set(stranger)),
      ("3 fill", Map(stranger -> own(3)), Set(stranger))).wrongTakes(Map(stranger -> "tmdb:3"), byAnswers) shouldBe empty
    // its film standing through the wait (DE Filmwelt Grünstadt's "Titans"): the arrival ended it all the same
    val standing = TakeFlips.Served("tmdb:1", "OwnMatch: own match", pending = true)
    val none     = TakeFlips.Served("none", "Pending", pending = true)
    thePoint {
      replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 scrape", Map(stranger -> standing), Set(stranger)),
        ("3 fill", Map(stranger -> none), Set(stranger))).wrongTakes(Map(stranger -> "tmdb:3"), byAnswers) shouldBe empty
      // answers putting it to wait end it as answers
      replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 fill", Map(stranger -> standing), Set(stranger)),
        ("3 scrape", Map(stranger -> none), Set(stranger))).wrongTakes(Map(stranger -> "tmdb:3"), byAnswers).map(_.take.step) shouldBe
        Seq("1 boot")
    }
  }

  "a take the listings moving took away" should "be the population's, no wrong take" in {
    replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 fill", Map(stranger -> own(2)), Set(stranger)),
      ("3 scrape", Map(stranger -> own(3)), Set(stranger))).wrongTakes(Map(stranger -> "tmdb:3"), byAnswers).map(_.take.step) shouldBe
      Seq("1 boot")
  }

  /** A cold start's applies, every one answers alone: the transient the what-if replays. */
  private def applies(takes: Map[ListingKey, TakeFlips.Served]*): TakeFlips =
    replay(takes.zipWithIndex.map { case (t, i) => (s"apply ${i + 1}", t, Set.empty[ListingKey]) }*)
  private val waiting = TakeFlips.Served("none", "Pending", pending = true)

  "a cold start's waiting take serving none, then settling" should "change once, and count as served none until it settles" in {
    val takes = applies(Map(stranger -> waiting, other -> own(1)), Map(stranger -> waiting, other -> own(1)),
      Map(stranger -> own(3), other -> own(1)))
    takes.unsteady(byAnswers) shouldBe empty
    takes.servedNone(Seq(stranger, other), Map(stranger -> "tmdb:3", other -> "tmdb:1")) shouldBe Vector(1, 1, 0)
  }

  "a provisional film the settled data does not take" should "be unsteady: none -> B -> A" in {
    val unsteady = applies(Map(stranger -> provisional(2)), Map(stranger -> own(3))).unsteady(byAnswers)
    unsteady.map(_.films) shouldBe Seq("none -> tmdb:2 -> tmdb:3")
    unsteady.head.line should include("[apply 1: OwnMatch: own match]")
  }

  /** Listings move at a boot or a scrape, as the drift harness reads its steps (scripts.IdentityDrift.byAnswers). */
  private val answersOnly: String => Boolean = step => !step.contains("boot") && !step.contains("scrape")

  "an in-between value going back" should "be unsteady: A -> B -> A, and film -> none -> film" in {
    replay(("1 boot", Map(stranger -> own(1), other -> own(5)), Set.empty), ("2 fill", Map(stranger -> provisional(2), other -> waiting), Set.empty), ("3 fill", Map(stranger -> own(1), other -> own(5)), Set.empty))
      .unsteady(answersOnly).map(_.films).shouldBe(Seq("none -> tmdb:1 -> tmdb:2 -> tmdb:1", "none -> tmdb:5 -> none -> tmdb:5"))
  }

  // the owner, 2026-12-05: "keep current take for everyone including new one until it changes" -- a cluster's settled film
  // stands while it waits, for a listing that joined too (agreement.StandingTakes); and "hold only the blanking writes, per
  // cluster": a deploy's wait is held on the film the site shows (BlankHolds), so its none in between fails like any other
  "an unsteady listing" should "serve a value in between unless only its cluster's standing film came between" in {
    val decidedNone = TakeFlips.Served("none", "NoCandidate: none")
    def standingOn(film: Int) = TakeFlips.Served(s"tmdb:$film", "Agreed", pending = true, standing = true)
    val takes = replay(("1 boot", Map(stranger -> own(1), other -> own(5), third -> own(7), fourth -> own(8)), Set.empty),
      ("2 scrape", Map(stranger -> provisional(2), other -> waiting, third -> decidedNone, fourth -> standingOn(8), fifth -> standingOn(8)),
        Set(stranger, other, third, fourth, fifth)),
      ("3 settle", Map(stranger -> own(1), other -> own(5), third -> own(7), fourth -> own(9), fifth -> own(9)), Set.empty))
    // a listing not unsteady at all serves nothing in between
    val inBetween = takes.unsteady(answersOnly).map(u => u.key -> u.inBetween).toMap.withDefaultValue(false)
    // A -> B -> A: a provisional film in between; A -> none -> A, the none decided or waited
    inBetween(stranger) shouldBe true
    inBetween(third) shouldBe true
    inBetween(other) shouldBe true
    // its cluster's settled film standing, then settled otherwise: one change, the joiner's arrival aside
    inBetween(fourth) shouldBe false
    inBetween(fifth) shouldBe false
    // nor is the film standing for the joiner a temporary wrong take (R1), though the settled data takes another
    takes.wrongTakes(Map(fourth -> "tmdb:9", fifth -> "tmdb:9").withDefaultValue(TakeFlips.NoFilm), answersOnly).filter(w => Set(fourth, fifth)(w.key)) shouldBe empty
    // A -> none (Pending, from a deploy on) -> A: a restart's wait is no exception any more (BlankHolds holds it in the
    // store); an older ref asking with its restarts is judged by the same rule
    val deployed = replay(("1 boot", Map(other -> own(5)), Set.empty), ("2 deploy", Map(other -> waiting), Set.empty),
      ("3 fill", Map(other -> TakeFlips.Served("none", "Pending: other", pending = true)), Set.empty), ("4 fill", Map(other -> own(5)), Set.empty))
      .unsteady(answersOnly)
    thePoint {
      deployed.map(_.films) shouldBe Seq("none -> tmdb:5 -> none -> tmdb:5")
      deployed.head.inBetween shouldBe true
      deployed.head.inBetween((_: String) => true) shouldBe true
    }
  }

  "a take going Pending on the same film, then moved once after a scrape" should "be steady" in {
    replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 fill", Map(stranger -> provisional(1)), Set.empty),
      ("3 scrape", Map(other -> own(4)), Set(other)), ("4 fill", Map(stranger -> own(2), other -> own(4)), Set.empty))
      .unsteady(answersOnly) shouldBe empty
  }

  "a listing served once" should "be a wrong take only where the full data takes another film, and unrecorded ones serve none throughout" in {
    val once = replay(("1 boot", Map(stranger -> own(1)), Set.empty), ("2 fill", Map(stranger -> own(1)), Set.empty))
    once.wrongTakes(Map(stranger -> "tmdb:3"), byAnswers).map(w => (w.take.step, w.before)) shouldBe Seq(("1 boot", None))
    once.wrongTakes(Map(stranger -> "tmdb:3"), byAnswers).map(_.line) shouldBe
      Seq("Riverside Theatre Woodbridge | The Stranger: first take -> tmdb:1 [1 boot: OwnMatch: own match]; the full data takes tmdb:3")
    once.wrongTakes(Map(stranger -> "tmdb:1"), byAnswers) shouldBe empty
    once.servedNone(Seq(other), Map(other -> "tmdb:1")) shouldBe Vector(1, 1)
    once.servedNone(Seq(other), Map(other -> TakeFlips.NoFilm)) shouldBe Vector(0, 0)
  }

  "a take with no film and a pending answer" should "be a wait, and no stretch without a take is a value in between" in {
    waiting.waiting shouldBe true
    own(1).waiting shouldBe false
    TakeFlips.Served("none", "Decided: none").waiting shouldBe false
    TakeFlips.Unsteady(stranger, Vector.empty).inBetween shouldBe false
  }

  "a provisional film followed by a wait with no film" should "be wrong until a decided take ends its stretch, the wait no end of it" in {
    replay(("1 boot", Map(stranger -> provisional(2)), Set.empty), ("2 fill", Map(stranger -> waiting), Set.empty),
      ("3 answer", Map(stranger -> own(3)), Set.empty)).wrongTakes(Map(stranger -> "tmdb:3"), byAnswers).map(_.take.step) shouldBe Seq("1 boot")
  }
}
