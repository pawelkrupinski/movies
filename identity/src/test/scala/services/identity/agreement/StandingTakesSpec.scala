package services.identity.agreement

import services.identity.ModelResolution
import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.Question

/** A cluster's last settled take stands while its take waits ([[StandingTakes]]): served in the waiting take's place,
 *  typed by the hold, while that take takes no film or another film over the same listings and for at most
 *  [[AgreementStage.HoldAtMost]] — no film past it, or with none settled (R1) — and the hold ends once nothing is
 *  waited on. */
class StandingTakesSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val (muza, multikino) = (listing(KinoMuza, "Klondike", year = Some(2022)), listing(Multikino, "Klondike", year = Some(2022)))
  private val record            = Question.Record(913760)

  private def took(film: Option[Int], listings: Listing*) =
    ResolverDecision(listings.map(_.key), film, 0.9, ResolverDecision.Basis.Agreed, Nil)()

  /** One apply at `clock`'s instant: `model` keyed "7", taken as `take`, served by `standing` while the cluster waits on `waits`. */
  private def served(standing: StandingTakes, clock: java.time.Clock, model: ResolverDecision, take: ResolverDecision,
                     waits: Set[Question] = Set.empty) = {
    val pass = new AgreementPass(1L, 1)
    pass.keys.put(model, "7")
    val got = standing.served(ModelResolution.of(model), Seq(take), pass, _ => Seq(waits).filter(_.nonEmpty), clock.millis()).head
    (got, pass)
  }

  "A cluster whose take waits and takes no film" should "be served its last settled take over the same listings, keyed as its cluster" in {
    val clock    = new _root_.tools.MutableClock(_root_.tools.SpecClock.Pinned.instant())
    val standing = new StandingTakes
    val model    = took(None, muza, multikino)
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, clock, model, agreed)._1 shouldBe agreed
    val waiting  = took(None, muza, multikino)
    val (got, pass) = served(standing, clock, waiting, waiting, Set(record))
    got shouldBe theSameInstanceAs (agreed)
    pass.keys.get(agreed) shouldBe "7"
    standing.holdOf("7", agreed.members).map(_.waits) shouldBe Some(Set(record))
    standing.held(clock.millis()).listings shouldBe 2
    clock.advanceSeconds(3)
    val (settled, ended) = served(standing, clock, waiting, waiting)
    settled shouldBe theSameInstanceAs (waiting)
    ended.holdsEnded.toSeq shouldBe Seq(3.0)
    standing.held(clock.millis()).listings shouldBe 0
  }

  it should "stand for at most the bound, then be served as it stands" in {
    val clock    = new _root_.tools.MutableClock(_root_.tools.SpecClock.Pinned.instant())
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, clock, agreed, agreed)
    val waiting  = took(None, muza, multikino)
    served(standing, clock, waiting, waiting, Set(record))._1 shouldBe agreed
    standing.due(clock.millis()) shouldBe false
    clock.advance(AgreementStage.HoldAtMost)
    standing.due(clock.millis()) shouldBe true
    val (got, pass) = served(standing, clock, waiting, waiting, Set(record))
    got shouldBe theSameInstanceAs (waiting)
    pass.holdsBounded.toSeq shouldBe Seq(AgreementStage.HoldAtMost.toSeconds.toDouble)
    standing.due(clock.millis()) shouldBe false
  }

  // R1, no temporary wrong resolves (the owner, 2026-12-04: "keep the last good take or show none"): a take that waits
  // serves no film it found while its answers are missing
  "A cluster whose take waits and takes a film" should "be served its last settled take, or no film when it has none" in {
    val clock    = _root_.tools.SpecClock.Pinned
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, clock, agreed, agreed)
    val provisional = took(Some(1), muza, multikino)
    served(standing, clock, provisional, provisional, Set(record))._1 shouldBe theSameInstanceAs (agreed)
    served(standing, clock, agreed, agreed, Set(record))._1 shouldBe theSameInstanceAs (agreed)   // its own film waits as it stands
    val fresh       = new StandingTakes
    val (none, pass) = served(fresh, clock, provisional, provisional, Set(record))
    (none.film, none.fallback, none.members) shouldBe ((None, None, provisional.members))
    pass.keys.get(none) shouldBe "7"
    served(fresh, clock, provisional, provisional)._1 shouldBe theSameInstanceAs (provisional)   // its wait ended: decided
  }

  "A cluster whose listings moved" should "be served its take as it stands, nothing held" in {
    val clock    = _root_.tools.SpecClock.Pinned
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, clock, agreed, agreed)
    val reshaped = took(None, muza)
    served(standing, clock, reshaped, reshaped, Set(record))._1 shouldBe theSameInstanceAs (reshaped)
    standing.held(clock.millis()).listings shouldBe 0
  }
}
