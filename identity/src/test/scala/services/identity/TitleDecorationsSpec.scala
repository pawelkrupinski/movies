package services.identity

import services.identity.measures.{Film, IdentityMeasures, Measure, MeasuredListing, MultiFilmBill}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.TitleDecorations

/** The venue decorations the resolver strips (`TitleDecorations`); how they are learned is `TitleDecorationsLearnerSpec`'s (worker
 *  tests). The titles below are test data: nothing here reaches the resolver as a rule. */
class TitleDecorationsSpec extends AnyFlatSpec with Matchers {

  "A learned bill tail" should "make a film billed with a talk no double bill, and its title before the talk a shape" in {
    val d = TitleDecorations(Set.empty, Set.empty, Set(Seq("spotkanie", "z")))
    val talk = MeasuredListing("Kalafior przeznaczenia + spotkanie z reżyserką", decorations = d)
    MultiFilmBill.billsTwoWorks(talk) shouldBe false
    d.strip("Kalafior przeznaczenia + spotkanie z reżyserką") should contain("Kalafior przeznaczenia")
    MultiFilmBill.billsTwoWorks(MeasuredListing("Basia + Kocia Szajka", decorations = d)) shouldBe true
    MultiFilmBill.billsTwoWorks(MeasuredListing("Basia + Kocia Szajka + spotkanie z autorką", decorations = d)) shouldBe true
  }

  "Stripping" should "cut a learned decoration off either edge, keeping the title's own text" in {
    val d = TitleDecorations(Set(Seq("4dx", "rewind")), Set(Seq("2d", "pl"), Seq("w", "helios", "na", "scenie"), Seq("pokaz", "w", "dkf")))
    d.strip("(4DX Rewind) Shrek") shouldBe Seq("Shrek")
    d.strip("André Rieu. Niech żyje Maastricht! w Helios na Scenie") shouldBe Seq("André Rieu. Niech żyje Maastricht!")
    d.strip("LALKA 2D PL") shouldBe Seq("LALKA")
    d.strip("Crash (pokaz w DKF)") shouldBe Seq("Crash")
    d.strip("Shrek") shouldBe Nil
    d.strip("2D PL") shouldBe Nil
    // Only at an edge: a decoration inside a title is part of it.
    d.strip("Shrek 2D PL Special") shouldBe Nil
  }

  it should "never cut a run that joins the title's own words to a delimited piece: that is the title running on" in {
    // DE Gloria Palast's and Kinopolis Bad Homburg's "Renoir und die Liebe (Exhibition On Screen)": learned around "Renoir"
    // alone (recording 38713274617), the suffix took "und die Liebe" with the series' bracket, and the bare "Renoir" was
    // agreed to Hayakawa's 2025 feature. PL "Sztuka na ekranie: Egon Schiele. Poza tabu" left "tabu" so. A decoration is
    // one piece of billing — a bracket, a banner, a tag — never words of the title and a piece beside them.
    val d = TitleDecorations(Set(Seq("sztuka", "na", "ekranie", "egon", "schiele", "poza")),
      Set(Seq("und", "die", "liebe", "exhibition", "on", "screen"), Seq("pokaz", "w", "dkf")))
    d.strip("Renoir und die Liebe (Exhibition On Screen)") shouldBe Nil
    d.strip("Sztuka na ekranie: Egon Schiele. Poza tabu") shouldBe Nil
    // One piece, delimited or not, is still cut, whatever separates it from the title.
    d.strip("Crash (pokaz w DKF)") shouldBe Seq("Crash")
    d.strip("Crash: pokaz w DKF") shouldBe Seq("Crash")
  }

  it should "become a title shape, searched and read by the title relation" in {
    val d = TitleDecorations(Set(Seq("4dx", "rewind")), Set(Seq("2d", "pl")))
    val l = MeasuredListing("(4DX Rewind) Shrek 2D PL", decorations = d)
    l.shapes should contain allOf ("Shrek 2D PL", "(4DX Rewind) Shrek", "Shrek")
    IdentityMeasures.searchQueries(l) should contain("Shrek")
    IdentityMeasures.titleRelation(l, Film("Shrek")) shouldBe Measure.Category("segment")
    IdentityMeasures.titleRelation(l.copy(decorations = TitleDecorations.None), Film("Shrek")) shouldBe
      Measure.Category("overlap")
  }

  it should "add the undecorated title's group to the venues that corroborate a listing" in {
    val d = TitleDecorations(Set.empty, Set(Seq("2d", "pl")))
    IdentityMeasures.titleGroups(MeasuredListing("Mistyczka 2D PL", decorations = d)) shouldBe Seq("mistyczka2dpl", "mistyczka")
    IdentityMeasures.titleGroups(MeasuredListing("Mistyczka 2D PL")) shouldBe Seq("mistyczka2dpl")
    // A delimited banner segment is not a decoration: it keeps the listing's own group only.
    IdentityMeasures.titleGroups(MeasuredListing("Kino Seniora: Mistyczka", decorations = d)) shouldBe Seq("kinoseniora" + "mistyczka")
  }

  "The decorations artefact" should "be read from the classpath where it is, and read as none where it is missing" in {
    (TitleDecorations.fromResource(TitleDecorations.ResourcePath).isDefined, TitleDecorations.fromResource("services/identity/no-such-decorations.json")) shouldBe
      ((true, None))
  }
}
