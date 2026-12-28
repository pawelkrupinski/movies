package services.identity.measures

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The edges of the search measures: which pieces a listing searches, when a slash joins two works, when a piece stands for
 *  the whole title, and what an IMDb id, a written year or a pool's rivals are. */
class SearchMeasuresEdgesSpec extends AnyFlatSpec with Matchers {
  import SearchMeasures.*

  "a split piece of one letter" should "be searched only where it is the whole title, or one of the listing's titles' letters" in {
    searchQueries(MeasuredListing("Aaa Bbb - W.")) should not contain "W."
    searchQueries(MeasuredListing("Aaa Bbb - W", originalTitle = Some("W"))) should contain ("W")
    searchQueries(MeasuredListing("Aaa Bbb - 7")) should contain ("7")
  }

  "a slash" should "join another work when any of the listing's titles joins one the film's titles hold none of" in {
    val film = Film("Zzz Yyy")
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd"), film) shouldBe true
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd", rawTitle = Some("Plain")), film) shouldBe true
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd / Eee Fff"), Film("Zzz Yyy")) shouldBe true
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd"), Film("Aaa Bbb", alternativeTitles = Seq("Ccc Ddd"))) shouldBe false
  }

  it should "leave a piece that names no work, a title of no words and a film whose every title holds the piece" in {
    joinsAnotherWork(MeasuredListing("Barwy ochronne / dubbing - Nasze Kino"), Film("Barwy ochronne")) shouldBe false
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd"), Film("Zzz Yyy", alternativeTitles = Seq("!!!"))) shouldBe true
    joinsAnotherWork(MeasuredListing("Barwy ochronne / Camouflage"), Film("Barwy ochronne", alternativeTitles = Seq("Camouflage"))) shouldBe false
  }

  it should "peel the banner before the first piece a search title holds, and no piece of no words" in {
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd", searchTitles = Seq("Ccc Ddd")), Film("Ccc Ddd")) shouldBe false
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd", searchTitles = Seq("Ccc Ddd", "Zzz Yyy")), Film("Ccc Ddd")) shouldBe false
    joinsAnotherWork(MeasuredListing("Ccc Ddd / Aaa Bbb", searchTitles = Seq("Ccc Ddd")), Film("Aaa Bbb")) shouldBe true
    joinsAnotherWork(MeasuredListing("!! / Ccc Ddd", searchTitles = Seq("Ccc Ddd")), Film("Ccc Ddd")) shouldBe false
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd", searchTitles = Seq("Ccc Ddd Xxx")), Film("Ccc Ddd")) shouldBe false
    joinsAnotherWork(MeasuredListing("Aaa Bbb / Ccc Ddd", searchTitles = Seq("Ccc")), Film("Ccc Ddd")) shouldBe false
    joinsAnotherWork(MeasuredListing("!! / Ccc Ddd", searchTitles = Seq("Ccc Ddd")), Film("Zzz Yyy")) shouldBe false
  }

  "a piece standing for the whole title" should "run to the words asked, and carry no numbered set nor a year of another edition" in {
    def stands(title: String, film: Film, words: Int = 2) = pieceStandsForTheWhole(MeasuredListing(title), film, words)
    stands("Bhutan - Trails of Happiness", Film("Bhutan")) shouldBe false
    stands("Bhutan - Trails of Happiness", Film("Bhutan"), words = 1) shouldBe true
    stands("Dune Part - Extended", Film("Dune Part")) shouldBe true
    stands("Dune Part Two - Extended", Film("Dune Part Two")) shouldBe true
    stands("Dune Part Two - Extended", Film("Zzz")) shouldBe false
    stands("Bolek i Lolek - zestaw IV", Film("Bolek i Lolek")) shouldBe false
    stands("Bolek i Lolek - zestaw", Film("Bolek i Lolek")) shouldBe true
    stands("Disney Junior Cinema Club 2026", Film("Disney Junior Cinema Club", year = Some(2024))) shouldBe false
    stands("Disney Junior Cinema Club 2026", Film("Disney Junior Cinema Club", year = Some(2026))) shouldBe true
    stands("Disney Junior Cinema Club 2026", Film("Disney Junior Cinema Club")) shouldBe true
    stands("Disney Junior Cinema Club", Film("Disney Junior Cinema Club", year = Some(2024))) shouldBe true
    stands("Disney Junior Cinema Club 2026 1900", Film("Disney Junior Cinema Club", year = Some(2026))) shouldBe true
  }

  "an IMDb id" should "be a number after `tt`, none for anything else, and none made of no number" in {
    imdbNumber(ImdbId("tt0064570")) shouldBe 64570
    imdbNumber(ImdbId("xx0064570")) shouldBe 0
    imdbNumber(ImdbId("tt0000000")) shouldBe 0
    imdbNumber(ImdbId("tt-5")) shouldBe 0
    imdbNumber(ImdbId("ttabc")) shouldBe 0
    imdbId(64570) shouldBe Some(ImdbId("tt0064570"))
    imdbId(0) shouldBe None
  }

  "an IMDb title" should "be taken only where no year, director, numbered set or stage work stands against the film" in {
    takesImdbTitle(MeasuredListing("Miłość 2024"), Film("Miłość")) shouldBe true
    takesImdbTitle(MeasuredListing("Miłość 2024"), Film("Miłość", year = Some(2012))) shouldBe false
    takesImdbTitle(MeasuredListing("Miłość", year = Some(2024)), Film("Miłość", year = Some(2012))) shouldBe false
    takesImdbTitle(MeasuredListing("Miłość", directors = Seq("Ben Stassen")), Film("Miłość", directors = Some(Seq("Michael Haneke")))) shouldBe false
    takesImdbTitle(MeasuredListing("Miłość", directors = Seq("Michael Haneke")), Film("Miłość", directors = Some(Seq("Michael Haneke")))) shouldBe true
    takesImdbTitle(MeasuredListing("Miłość", directors = Seq("Michael Haneke")), Film("Miłość")) shouldBe true
    takesImdbTitle(MeasuredListing("Bolek i Lolek - zestaw IV"), Film("Bolek i Lolek")) shouldBe false
  }

  "the rivals of a film" should "be the other films the title names as closely, never the film itself" in {
    val pool = Map(TmdbId(1) -> Film("Lalka"), TmdbId(2) -> Film("Lalka"), TmdbId(3) -> Film("Zzzz"), TmdbId(4) -> Film("Lalka"))
    rivals(MeasuredListing("Lalka"), pool, TmdbId(1)) shouldBe 2
    rivals(MeasuredListing("Lalka"), pool, TmdbId(3)) shouldBe 3
  }

  "the title groups of a search" should "leave out a title of no keyed words" in {
    searchGroupsAny(MeasuredListing("Lalka", searchTitles = Seq("Lalka", "!!!", "Lalka"))) shouldBe Seq(IdentityMeasures.key("Lalka"))
  }

  "a stage work's searches" should "ask nothing of a title that names its season" in {
    stageWorkQueries(MeasuredListing("Royal Ballet & Opera im Kino: Manon", year = Some(2026))) should contain ("Manon 2026")
    stageWorkQueries(MeasuredListing("Royal Ballet & Opera 2026/27: Manon", year = Some(2026))) shouldBe Nil
  }
}
