package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.IdentityCalibration.{Bin, Calibration, ScopeModel, SignalWeights}
import services.identity.measures.Measure
import services.identity.measures.Measure.{Category, Missing, Number}

/** A calibration's scoring read through hand-made weights: a scope it lacks, one with no signal, a number named by its bin,
 *  and the probability a log-odds map comes to. */
class IdentityCalibrationScoringSpec extends AnyFlatSpec with Matchers {
  private val ageBins = Seq(Bin(None, Some(1.0), -2.0, 1, 9), Bin(Some(2.0), Some(10.0), 1.5, 9, 1), Bin(Some(300.0), None, 5.0, 9, 0))
  private val year    = SignalWeights("category", categories = Map("same" -> 2.0, "other" -> -1.0), missing = Map("film" -> -0.5))
  private val gap     = SignalWeights("number", bins = ageBins)
  private val model   = ScopeModel(-1.0, Map("year" -> year, "gap" -> gap), Calibration("isotonic", Seq(-4.0, 0.0, 0.0, 4.0, 8.0), Seq(0.0, 0.2, 0.6, 0.9, 1.0)))
  private val bare    = ScopeModel(0.5, Map.empty, Calibration("logistic", Nil, Nil))
  private val calibration = IdentityCalibration("t", Map("listing-film" -> model, "none" -> bare))

  "a calibration" should "refuse a scope its weights do not hold, naming it" in {
    val refused = intercept[NoSuchElementException](calibration.logOdds("listing-listing", Map.empty))
    refused.getMessage shouldBe "identity-weights.json has no scope 'listing-listing'"
  }

  it should "score a scope with no signal as its prior alone, through the logistic where the map holds no knot" in {
    calibration.logOdds("none", Map.empty) shouldBe 0.5
    calibration.contributionSum("none", Map.empty) shouldBe 0.0
    calibration.probability("none", Map.empty) shouldBe (1.0 / (1.0 + math.exp(-0.5)) +- 1e-12)
  }

  it should "weigh a category, a number by its bin, a missing side and an absent measure" in {
    def sum(measures: Map[String, Measure]) = calibration.contributionSum("listing-film", measures)
    sum(Map("year" -> Category("same"), "gap" -> Number(5.0))) shouldBe 3.5
    sum(Map("year" -> Missing("film"), "gap" -> Number(0.5))) shouldBe -2.5
    sum(Map("gap" -> Number(1.5))) shouldBe 0.0 // between two bins
    sum(Map("gap" -> Number(1000.0))) shouldBe 5.0
    calibration.logOdds("listing-film", Map("year" -> Category("same"))) shouldBe 1.0
    year.weight(Some(Category("other"))) shouldBe -1.0
    year.weight(None) shouldBe 0.0
  }

  it should "sum only the signals asked for, each as the worth says" in {
    val measures = Map[String, Measure]("year" -> Category("same"), "gap" -> Number(5.0))
    calibration.contributionSumWhere("listing-film", measures, (name, _) => name == "gap") shouldBe 1.5
    calibration.contributionSumWhere("listing-film", measures, (_, weight) => weight > 0, (_, weight) => weight * 2) shouldBe 7.0
    calibration.contributionSumWhere("listing-film", measures, (_, _) => false) shouldBe 0.0
  }

  it should "name each moving signal by the bin its number falls in, or as it reads when it is in none" in {
    val lines = calibration.evidence("listing-film", Map("year" -> Category("same"), "gap" -> Number(5.0)))
    lines shouldBe Seq("year=same +2.00", "gap=2..10 +1.50")
    calibration.evidence("listing-film", Map("gap" -> Number(1000.0))) shouldBe Seq("gap=300..* +5.00")
    calibration.evidence("listing-film", Map("gap" -> Number(1.5), "year" -> Missing("film"))) shouldBe Seq("year=missing:film -0.50")
    calibration.evidence("listing-film", Map("year" -> Category("other"))) shouldBe Seq("year=other -1.00")
  }

  it should "leave out a number whose bin weighs nothing and list the largest weight first, a tie by name" in {
    val flat  = SignalWeights("number", bins = Seq(Bin(None, Some(0.0), 0.0, 1, 1), Bin(Some(1.0), None, -2.0, 1, 1)))
    val scope = ScopeModel(0.0, Map("flat" -> flat, "year" -> year, "gap" -> gap), model.calibration)
    val own   = IdentityCalibration("o", Map("s" -> scope))
    own.evidence("s", Map("flat" -> Number(-1.0), "gap" -> Number(5.0))) shouldBe Seq("gap=2..10 +1.50")
    own.evidence("s", Map("flat" -> Number(3.0), "year" -> Category("same"), "gap" -> Number(5.0))) shouldBe
      Seq("flat=1..* -2.00", "year=same +2.00", "gap=2..10 +1.50")
  }

  it should "say a measure in a short line: a whole number whole, a fraction to two places, a missing side and an absent one" in {
    calibration.explain("listing-film", Map("gap" -> Number(5.0), "year" -> Category("same"))) shouldBe "year=same(+2.00) gap=5(+1.50)"
    val oneFraction = ScopeModel(0.0, Map("gap" -> SignalWeights("number", bins = Seq(Bin(None, None, 1.0, 1, 1)))), model.calibration)
    IdentityCalibration("f", Map("s" -> oneFraction)).explain("s", Map("gap" -> Number(2.5))) shouldBe "gap=2.50(+1.00)"
    IdentityCalibration("f", Map("s" -> oneFraction)).evidence("s", Map("gap" -> Number(2.5))) shouldBe Seq("gap=*..* +1.00")
    calibration.explain("listing-film", Map("year" -> Missing("film"))) shouldBe "year=missing:film(-0.50)"
  }

  "a calibration map" should "clamp at its ends, interpolate between knots and read a repeated knot as its upper probability" in {
    val map = model.calibration
    (map(-9.0), map(9.0)) shouldBe (0.0, 1.0)
    map(-2.0) shouldBe (0.1 +- 1e-12)
    map(6.0) shouldBe (0.95 +- 1e-12)
    map(0.0) shouldBe 0.6 // two knots at 0: the upper one's probability
  }
}
