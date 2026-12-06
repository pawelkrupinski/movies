package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SearchTitlesSpec extends AnyFlatSpec with Matchers {

  "SearchTitles.of" should "offer the curated spellings: the sources' original titles and the English title" in {
    SearchTitles.of("O dziewczynie skaczącej przez czas", Some("時をかける少女"),
      Seq("時をかける少女", "Toki o kakeru shôjo", "Toki o Kakeru Shōjo", "The Girl Who Leapt Through Time")) shouldBe
      Seq("時をかける少女", "Toki o kakeru shôjo", "Toki o kakeru shojo", "Toki o Kakeru Shōjo", "The Girl Who Leapt Through Time")
  }

  // Japanese, Chinese read in Cantonese, Persian: no transliteration knows the words, the sources do.
  it should "not add a machine romanisation where a curated one exists" in {
    SearchTitles.of("Parasite", Some("기생충"), Seq("기생충", "Gisaengchung", "Parasite")) shouldBe Seq("기생충", "Gisaengchung")
    SearchTitles.of("Chungking Express", Some("重慶森林"), Seq("重慶森林", "Chung Hing sam lam")) shouldBe Seq("重慶森林", "Chung Hing sam lam")
    SearchTitles.of("Kokuho", Some("国宝"), Seq("国宝", "Kokuhō")) shouldBe Seq("国宝", "Kokuhō")
  }

  it should "add an accent-free form of a curated spelling, so a search typed without accents finds it" in {
    SearchTitles.of("Smak wiśni", Some("طعم گيلاس"), Seq("طعم گيلاس", "Ta'm-e gīlās", "Taste of Cherry")) shouldBe
      Seq("طعم گيلاس", "Ta'm-e gīlās", "Ta'm-e gilas", "Taste of Cherry")
  }

  it should "romanise a non-Latin original by machine only when no source spells it in Latin letters" in {
    SearchTitles.of("Moskwa nie wierzy łzom", Some("Москва слезам не верит"), Nil) shouldBe
      Seq("Москва слезам не верит", "Moskva slezam ne verit")
    SearchTitles.of("Pies", Some("Σκυλί"), Seq("Σκυλί")) shouldBe Seq("Σκυλί", "Skyli")
  }

  // An abjad writes no short vowels, so its machine romanisation ("khrs nyst" for خرس نیست,
  // "Khers nist") is no spelling anybody types.
  it should "not romanise an Arabic or Hebrew script title by machine" in {
    SearchTitles.of("Dreamland", Some("رویاشهر"), Seq("رویاشهر")) shouldBe Seq("رویاشهر")
    SearchTitles.of("Pies", Some("כלב"), Nil) shouldBe Seq("כלב")
  }

  // A spelling reads as the strongest script among its letters: an abjad over any other, any other over Latin.
  it should "read a spelling of mixed scripts by its strongest one, and one with no letters as it is" in {
    SearchTitles.of("Pies", Some("Σκυλί 2 Dog"), Nil) shouldBe Seq("Σκυλί 2 Dog", "Skyli 2 Dog")
    SearchTitles.of("Pies", Some("Dog כלב"), Nil) shouldBe Seq("Dog כלב")
    SearchTitles.of("Pies", Some("Σκυλί"), Seq("Dóg כלב Σ")) shouldBe Seq("Σκυλί", "Skyli", "Dóg כלב Σ")
    SearchTitles.of("Pies", Some("1917"), Nil) shouldBe Seq("1917")
  }

  // A document projected before the curated spellings existed still offers its original title.
  it should "fall back to the original title when the read model has no curated spellings yet" in {
    SearchTitles.of("Zimna wojna", Some("Cold War"), Nil) shouldBe Seq("Cold War")
  }

  it should "offer nothing that is the title again, or blank" in {
    SearchTitles.of("Dune", None, Nil) shouldBe Nil
    SearchTitles.of("Dune", Some("Dune"), Seq("  DUNE ")) shouldBe Nil
    SearchTitles.of("Dzień", Some("Dzień"), Seq("   ")) shouldBe Nil
  }

  // The transliterators are shared by every render: lent one caller at a time, so threads racing over the same
  // titles read what a single thread reads.
  it should "give the same spellings to threads asking at once as to one asking alone" in {
    val asked    = Seq(("Pies", Some("Σκυλί"), Seq("Σκυλί")), ("Smak wiśni", Some("طعم گيلاس"), Seq("Ta'm-e gīlās")),
                       ("Moskwa", Some("Москва слезам не верит"), Seq.empty[String]))
    val alone    = asked.map { case (title, original, curated) => SearchTitles.of(title, original, curated) }
    val together = java.util.concurrent.Executors.newFixedThreadPool(8)
    try {
      val futures = Seq.fill(64)(together.submit(() => asked.map { case (title, original, curated) => SearchTitles.of(title, original, curated) }))
      futures.map(_.get(_root_.tools.SpecTimeouts.Run.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)).distinct shouldBe Seq(alone)
    } finally { together.shutdown(); together.awaitTermination(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); () }
  }
}
