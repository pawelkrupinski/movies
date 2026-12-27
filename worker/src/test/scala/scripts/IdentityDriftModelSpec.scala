package scripts

import scripts.IdentityDrift.{Schedule, Step}
import services.SeededProperties
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Path

/**
 * THE MODEL TEST of the drift harness: incremental = whole under a RANDOM worker life. [[IdentityDrift]]'s gate replays one
 * fixed life ([[Schedule.Fixed]]) over a seed's random arrangement; here the life itself is drawn -- how many venues boot,
 * how many waves the rest arrive in, and every step after the boot in random order and batching: arrivals, fills of a
 * random share of the held answers, the stage's questions answered, re-scrapes, a leaver gone and back, deploys under
 * the same rules and new ones, with projections between some steps and not others (several events read by one
 * projection) -- and played through the same [[IdentityDrift.Worker]] (the model, the input gate, retention, the stage,
 * BSON stores across deploys) over committed drift slices. At every SETTLED point (every answer filed, the stage asked
 * to its fixpoint, the whole population present) its takes must equal a whole resolve of the same facts, as the gate's
 * checkpoints are compared ([[IdentityDrift.replay]]): no tolerance beyond the drift allow-list.
 *
 * What it adds to IncrementalWholeEquivalenceSpec and LateInputEquivalenceSpec (the identity module's model and stage
 * over generated corpora and per-kind late inputs): the WORKER's incremental path over recorded slices, its event order
 * and batching drawn. Seeds: [[SeededProperties]] (`PROPERTY_SEED` moves them); a red prints the case's seed, its schedule
 * and the smallest schedule still diverging ([[IdentityDriftModelSpec.smallest]]).
 */
class IdentityDriftModelSpec extends AnyFlatSpec with Matchers with SeededProperties {
  import IdentityDriftModelSpec._

  override protected val Cases: Int = 96

  private val allowed = IdentityDrift.allowList(IdentityDriftSlicesSpec.Fixtures.resolve("identity-drift-allow.tsv"))

  "the worker's incremental identity" should "take, at every settled point of a random life, what a whole resolve of the same facts takes" in {
    forSeeded(Draw) { drawn =>
      val found = divergences(drawn, allowed)
      if (found.nonEmpty) {
        val least = smallest(drawn, d => divergences(d, allowed).nonEmpty)
        withClue(s"smallest schedule still diverging: ${least.schedule.steps.mkString(", ")} (boot ${least.schedule.boot}, " +
          s"${least.schedule.waves} wave(s)), divergences ${divergences(least, allowed).mkString("; ")}: ")(found shouldBe empty)
      }
    }
  }

  "a drawn life" should "arrive every wave, bring its leavers back and end settled, a settle only over the whole population" in {
    forSeeded(Draw) { drawn =>
      val steps = drawn.schedule.steps
      steps.collect { case Step.Arrive(w) => w }.sorted shouldBe (0 until drawn.schedule.waves)
      steps.lastOption.collect { case Step.Settle(name) => name } shouldBe Some("settled")
      lifeOf(steps).collect { case (Step.Settle(_), arrived, away) => (arrived, away) }.distinct shouldBe Seq((drawn.schedule.waves, false))
      steps.count(_ == Step.Leave) shouldBe steps.count(_ == Step.Return)
    }
  }
}

object IdentityDriftModelSpec {

  /** The slices a life is played over: every committed drift slice whose fixed replay costs at most [[CostCap]] seconds
   *  (drift-slice-costs.tsv, an unmeasured one its median, as [[IdentityDriftSlicesSpec.shards]] reads it), a case drawing
   *  one: a case is then a second or so. Measured 2026-12-27 with the model not seeing a re-answered venue page again
   *  (`answered.details` dropped in IncrementalResolver): drawn lives found it on US "Parkway Drive: Home" (2 of 3) and UK
   *  Torrington "Dracula" (1 of 3), the fixed life on seeds 1-3 on no slice at all. */
  val CostCap: Double = 10.0
  val Slices: Seq[Path] = {
    val of = IdentityDriftSlicesSpec.costOf(IdentityDriftSlicesSpec.AllSlices, IdentityDriftSlicesSpec.costs(IdentityDriftSlicesSpec.CostsFile))
    IdentityDriftSlicesSpec.AllSlices.filter(of(_) <= CostCap)
  }

  /** One case: a slice, the fill draws' seed, and the steps drawn (`raw`, as drawn; [[schedule]], made a life). */
  final case class Drawn(slice: Path, seed: Int, boot: Double, waves: Int, raw: Seq[Step]) {
    def schedule: Schedule = Schedule(boot, waves, lived(raw, waves))
    override def toString: String =
      s"${IdentityDriftSlicesSpec.sliceKey(slice)} seed $seed boot $boot waves $waves: ${schedule.steps.mkString(", ")}"
  }

  private def step(waves: Int): Gen[Step] = Gen.frequency(
    3 -> Gen.choose(0, waves - 1).map(Step.Arrive(_)),
    2 -> Gen.oneOf(0.25, 0.5, 1.0).map(Step.Fill(_)),
    2 -> Gen.const(Step.Answer),
    2 -> Gen.const(Step.Rescrape),
    1 -> Gen.const(Step.Leave),
    1 -> Gen.const(Step.Return),
    1 -> Gen.oneOf(false, true).map(Step.Deploy(_)),
    3 -> Gen.const(Step.Project("")),
    1 -> Gen.const(Step.Settle("")))

  val Draw: Gen[Drawn] = for {
    slice <- Gen.oneOf(Slices)
    seed  <- Gen.choose(1, 1000000)
    boot  <- Gen.oneOf(0.5, 0.7, 0.9)
    waves <- Gen.choose(1, 4)
    n     <- Gen.choose(4, 18)
    raw   <- Gen.listOfN(n, step(waves))
  } yield Drawn(slice, seed, boot, waves, raw)

  /** Each step with how many waves arrived and whether the leavers are away before it. */
  def lifeOf(steps: Seq[Step]): Seq[(Step, Int, Boolean)] = {
    val before = steps.scanLeft((Set.empty[Int], false)) { case ((arrived, away), s) =>
      (s match { case Step.Arrive(w) => arrived + w; case _ => arrived },
        s match { case Step.Leave => true; case Step.Return => false; case _ => away })
    }
    steps.zip(before).map { case (s, (arrived, away)) => (s, arrived.size, away) }
  }

  /** `raw` made a life: each wave arrives once, a leaver leaves only while present and returns only while away, a
   *  settle only once every wave arrived and none is away (each named `settled-<n>`), and the life ends with the waves
   *  not yet arrived, the leavers back, a projection and the last settle, `settled`. */
  def lived(raw: Seq[Step], waves: Int): Seq[Step] = {
    final case class At(arrived: Set[Int], away: Boolean, settles: Int, kept: Vector[Step])
    val end = raw.foldLeft(At(Set.empty, away = false, 0, Vector.empty)) { (at, s) =>
      s match {
        case Step.Arrive(w) if at.arrived(w) || w >= waves                  => at
        case Step.Arrive(w)                                                 => at.copy(arrived = at.arrived + w, kept = at.kept :+ s)
        case Step.Leave if at.away                                          => at
        case Step.Leave                                                     => at.copy(away = true, kept = at.kept :+ s)
        case Step.Return if !at.away                                        => at
        case Step.Return                                                    => at.copy(away = false, kept = at.kept :+ s)
        case Step.Settle(_) if at.away || at.arrived.size < waves           => at
        case Step.Settle(_)                                                 => at.copy(settles = at.settles + 1, kept = at.kept :+ Step.Settle(s"settled-${at.settles + 1}"))
        case Step.Project(_)                                                => at.copy(kept = at.kept :+ Step.Project(""))
        case other                                                          => at.copy(kept = at.kept :+ other)
      }
    }
    val missing = (0 until waves).filterNot(end.arrived).map(Step.Arrive(_))
    end.kept ++ missing ++ Option.when(end.away)(Step.Return) ++ Seq(Step.Project(""), Step.Settle("settled"))
  }

  /** The divergences of `drawn`'s life from the whole resolve that `allowed` does not name, a line each. */
  def divergences(drawn: Drawn, allowed: Seq[IdentityDrift.Allowed]): Seq[String] = {
    val run      = new IdentityDrift.SliceRun(drawn.slice)
    val findings = IdentityDriftSlicesSpec.quietly(run.run(Seq(drawn.seed), IdentityDriftSlicesSpec.Gate, drawn.schedule, classify = false))
    findings.open(run.slice.country.code, allowed, Nil).divergences.map(d =>
      s"${d.key.venue} | ${d.key.rawTitle} at ${d.checkpoint}: whole ${d.whole.film}, incremental ${d.incremental.film}").distinct
  }

  /** The smallest `drawn` still failing: one raw step dropped at a time while it does, until no single drop does. */
  def smallest(drawn: Drawn, fails: Drawn => Boolean): Drawn =
    drawn.raw.indices.iterator.map(i => drawn.copy(raw = drawn.raw.patch(i, Nil, 1))).find(fails) match {
      case Some(less) => smallest(less, fails)
      case None       => drawn
    }
}
