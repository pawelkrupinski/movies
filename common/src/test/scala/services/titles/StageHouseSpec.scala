package services.titles

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StageHouseSpec extends AnyFlatSpec with Matchers {

  private def words(text: String): Seq[String] = TitleContainment.tokens(text).toSeq

  "parse" should "read one house a line, names split on a pipe, comments and blank lines aside, a house of two names or more" in {
    val lines = Iterator("# a comment", "# a|b", "", "   ", "Royal Ballet and Opera|Royal Opera House", "Lonely Name", "A B|C D|E F", "  Paris Opera|Pariser Oper  ", "x|", "|y")
    StageHouse.parse(lines) shouldBe Seq(
      Seq(Seq("royal", "ballet", "and", "opera"), Seq("royal", "opera", "house")),
      Seq(Seq("a", "b"), Seq("c", "d"), Seq("e", "f")),
      Seq(Seq("paris", "opera"), Seq("pariser", "oper")))
  }

  it should "keep a line of exactly two names" in {
    StageHouse.parse(Iterator("a|b")) shouldBe Seq(Seq(Seq("a"), Seq("b")))
  }

  "houses" should "hold the checked-in table" in {
    StageHouse.houses should contain(Seq(words("Royal Ballet and Opera"), words("Royal Opera House")))
    StageHouse.houses.flatten should contain(words("Pariser Oper"))
  }

  "parseSeasonBanners" should "read each banner's words and the countries its where column names" in {
    val rows = Iterator("# comment", "banner\twhere\twhy", "", "  ", "Royal Ballet and Opera\tuk\twhy", "RBO\tuk us\twhy", "Other 2026\tuk, de\twhy")
    StageHouse.parseSeasonBanners(rows) shouldBe Seq(
      StageHouse.SeasonBanner(Seq("royal", "ballet", "opera"), Set("GB")),
      StageHouse.SeasonBanner(Seq("rbo"), Set("GB", "US")),
      StageHouse.SeasonBanner(Seq("other"), Set("GB", "DE")))
  }

  it should "split a where column on commas and blanks, in any case" in {
    StageHouse.parseSeasonBanners(Iterator("X\tUK,US  de\twhy")).head.countries shouldBe Set("GB", "US", "DE")
  }

  it should "fail loudly on a row naming no country or an unknown code" in {
    an[IllegalArgumentException] should be thrownBy StageHouse.parseSeasonBanners(Iterator("Banner\t\twhy")).toList
    an[IllegalArgumentException] should be thrownBy StageHouse.parseSeasonBanners(Iterator("Banner\twhy")).toList
    val unknown = the[IllegalArgumentException] thrownBy StageHouse.parseSeasonBanners(Iterator("Banner\tzz\twhy")).toList
    unknown.getMessage should include("'Banner'").and(include("'zz'"))
    val none = the[IllegalArgumentException] thrownBy StageHouse.parseSeasonBanners(Iterator("Banner\t \twhy")).toList
    none.getMessage should include("names no country")
  }

  it should "drop a banner with no words left" in {
    StageHouse.parseSeasonBanners(Iterator("2026\tuk\twhy", "The\tuk\twhy", "RBO\tuk\twhy")).map(_.words) shouldBe Seq(Seq("rbo"))
  }

  it should "keep a banner word holding a digit and a letter" in {
    StageHouse.parseSeasonBanners(Iterator("Banner 2x 26\tuk\twhy")).head.words shouldBe Seq("banner", "2x")
  }

  it should "read the banner as the text before the first tab" in {
    StageHouse.parseSeasonBanners(Iterator("Banner\tuk")).head.words shouldBe Seq("banner")
    StageHouse.parseSeasonBanners(Iterator("\tuk\twhy")) shouldBe Nil
  }

  it should "join split initials in a banner, as isSeasonBanner reads them" in {
    StageHouse.parseSeasonBanners(Iterator("RB&O Season\tuk\twhy")).head.words shouldBe Seq("rbo", "season")
  }

  "seasonBanners" should "hold the checked-in rows" in {
    StageHouse.seasonBanners.map(_.words) should contain(Seq("rbo"))
    StageHouse.seasonBanners.find(_.words == Seq("rbo")).get.countries shouldBe Set("GB", "US")
  }

  "isSeasonBanner" should "say yes only where the banner's row names the country, as a run of the words, numbers out" in {
    StageHouse.isSeasonBanner(words("RBO Cinema Season 2026-27"), Some("GB")) shouldBe true
    StageHouse.isSeasonBanner(words("RBO Cinema Season 2026-27"), Some("US")) shouldBe true
    StageHouse.isSeasonBanner(words("RBO Kino Saison"), Some("DE")) shouldBe false
    StageHouse.isSeasonBanner(words("Royal Ballet and Opera Live"), Some("GB")) shouldBe true
    StageHouse.isSeasonBanner(words("Royal Ballet and Opera Live"), Some("US")) shouldBe false
    StageHouse.isSeasonBanner(words("RBO Cinema Season"), None) shouldBe false
    StageHouse.isSeasonBanner(words("Met Opera"), Some("GB")) shouldBe false
    StageHouse.isSeasonBanner(words("2026 RBO"), Some("GB")) shouldBe true
    StageHouse.isSeasonBanner(words("the RBO"), Some("GB")) shouldBe true
    StageHouse.isSeasonBanner(Seq("rb", "o", "26"), Some("GB")) shouldBe true
  }

  "initialsOf" should "take the first letters, numbers and the skipped words out" in {
    StageHouse.initialsOf(Seq("royal", "ballet", "opera")) shouldBe "rbo"
    StageHouse.initialsOf(Seq("the", "royal", "ballet", "and", "opera")) shouldBe "rbo"
    StageHouse.initialsOf(Seq("royal", "ballet", "und", "opera", "of", "26")) shouldBe "rbo"
    StageHouse.initialsOf(Seq("royal", "opera", "house", "2026")) shouldBe "roh"
    StageHouse.initialsOf(Seq("a1", "b")) shouldBe "ab"
    StageHouse.initialsOf(Nil) shouldBe ""
  }

  "initialsOfHouses" should "keep initials of three letters or more, from every name" in {
    val houses = Seq(Seq(Seq("royal", "ballet", "opera"), Seq("royal", "opera", "house")), Seq(Seq("metropolitan", "opera"), Seq("a", "b", "c", "d")))
    StageHouse.initialsOfHouses(houses) shouldBe Set("rbo", "roh", "abcd")
    StageHouse.initialsOfHouses(Seq(Seq(Seq("ab", "cd")))) shouldBe Set.empty
  }

  "initials, namedWithInitials and Words" should "derive from the table" in {
    StageHouse.initials should (contain("rbo").and(contain("roh")))
    StageHouse.initials.forall(_.length >= 3) shouldBe true
    StageHouse.namedWithInitials.exists(names => names.contains(Seq("roh")) && names.contains(Seq("rbo"))) shouldBe true
    StageHouse.namedWithInitials.exists(names => names.contains(words("Pariser Oper")) && names.contains(words("Paris Opera"))) shouldBe true
    StageHouse.Words should (contain("opera").and(contain("rbo")))
  }

  "initialsJoined" should "join a run of short words holding a single letter, nothing else" in {
    StageHouse.initialsJoined(Seq("rb", "o")) shouldBe Seq("rbo")
    StageHouse.initialsJoined(Seq("rb", "o", "carmen")) shouldBe Seq("rbo", "carmen")
    StageHouse.initialsJoined(Seq("carmen", "rb", "o")) shouldBe Seq("carmen", "rbo")
    StageHouse.initialsJoined(Seq("de", "la")) shouldBe Seq("de", "la")
    StageHouse.initialsJoined(Seq("de", "la", "cruz")) shouldBe Seq("de", "la", "cruz")
    StageHouse.initialsJoined(Seq("rb", "o", "x1")) shouldBe Seq("rbo", "x1")
    StageHouse.initialsJoined(Seq("a", "b", "c")) shouldBe Seq("abc")
    StageHouse.initialsJoined(Seq("abc", "a", "b")) shouldBe Seq("abc", "ab")
    StageHouse.initialsJoined(Seq("a")) shouldBe Seq("a")
    StageHouse.initialsJoined(Seq("rb", "o", "x", "yz")) shouldBe Seq("rboxyz")
    StageHouse.initialsJoined(Seq("1", "b")) shouldBe Seq("1", "b")
    StageHouse.initialsJoined(Seq("a", "bb", "ccc", "d", "e")) shouldBe Seq("abb", "ccc", "de")
    StageHouse.initialsJoined(Nil) shouldBe Nil
  }

  "splitInitials" should "see a house's initials punctuation split, and only those" in {
    StageHouse.splitInitials(Seq("carmen", "rb", "o", "2026")) shouldBe true
    StageHouse.splitInitials(Seq("carmen", "rbo")) shouldBe false
    StageHouse.splitInitials(Seq("carmen", "rbo", "rb", "o")) shouldBe false
    StageHouse.splitInitials(Seq("carmen", "ab", "c")) shouldBe false
    StageHouse.splitInitials(Nil) shouldBe false
  }

  "billed" should "see a house's word, its initials standing alone or split, and nothing a hyphen or a letter touches" in {
    StageHouse.billed(Seq("Paris Opera Ballett: Giselle")) shouldBe true
    StageHouse.billed(Seq("Die Dreigroschenoper")) shouldBe false
    StageHouse.billed(Seq("Operation Mincemeat")) shouldBe false
    StageHouse.billed(Seq("Tosca (ROH)")) shouldBe true
    StageHouse.billed(Seq("Tosca (roh)")) shouldBe true
    StageHouse.billed(Seq("ROH Tosca")) shouldBe true
    StageHouse.billed(Seq("Tosca ROH")) shouldBe true
    StageHouse.billed(Seq("Jin-Roh - Die Wolfsbrigade")) shouldBe false
    StageHouse.billed(Seq("Roh-Jin")) shouldBe false
    StageHouse.billed(Seq("Rohan")) shouldBe false
    StageHouse.billed(Seq("1ROH")) shouldBe false
    StageHouse.billed(Seq("ROH1")) shouldBe false
    StageHouse.billed(Seq("ÉROH")) shouldBe false
    StageHouse.billed(Seq("RB&O 26/27: Carmen")) shouldBe true
    StageHouse.billed(Seq("Carmen (RB+O 2026/27)")) shouldBe true
    StageHouse.billed(Seq("Plain film", "Tosca (ROH)")) shouldBe true
    StageHouse.billed(Seq("Plain film", "Another")) shouldBe false
    StageHouse.billed(Nil) shouldBe false
  }

  "particularWords" should "keep words of two letters or more, no number, no common word" in {
    StageHouse.particularWords(Seq("royal", "opera", "house", "2026", "a", "ab", "the")) shouldBe Seq("royal", "ab")
    StageHouse.particularWords(Seq("x1", "12", "met")) shouldBe Seq("x1", "met")
  }

  it should "drop every common word of the table and a relay's own" in {
    StageHouse.HouseCommonWords.foreach(word => StageHouse.particularWords(Seq(word)) shouldBe Nil)
    StageHouse.HouseCommonWords should (contain("live").and(contain("kinowy")).and(contain("staatsoper")).and(contain("na")))
  }

  "namesAHouseInParticular" should "need a word beside the art form and a relay's own" in {
    StageHouse.namesAHouseInParticular(words("Met Opera")) shouldBe true
    StageHouse.namesAHouseInParticular(words("RB&O")) shouldBe true
    StageHouse.namesAHouseInParticular(words("Opera")) shouldBe false
    StageHouse.namesAHouseInParticular(words("Ballet Live")) shouldBe false
    StageHouse.namesAHouseInParticular(Nil) shouldBe false
  }

  "namesOneHouse" should "match a shared particular word, a prefix of three letters, initials, or two names of one house" in {
    StageHouse.namesOneHouse(words("Royal Ballet and Opera"), words("Royal Opera House")) shouldBe true
    StageHouse.namesOneHouse(words("Met Opera"), words("Met Opera Live")) shouldBe true
    StageHouse.namesOneHouse(words("Met Opera"), words("Metropolitan Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Metropolitan Opera"), words("Met Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Me Opera"), words("Metropolitan Opera")) shouldBe false
    StageHouse.namesOneHouse(words("Metropolitan Opera"), words("Me Opera")) shouldBe false
    StageHouse.namesOneHouse(words("RBO"), words("Royal Ballet and Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Royal Ballet and Opera"), words("RBO")) shouldBe true
    StageHouse.namesOneHouse(words("ROH"), words("Royal Opera House")) shouldBe true
    StageHouse.namesOneHouse(words("ROH"), words("Royal Ballet and Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Royal Shakespeare Company"), words("Royal Ballet and Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Opera"), words("The Ballet")) shouldBe false
    StageHouse.namesOneHouse(words("Paris Opera"), words("Pariser Oper")) shouldBe true
    StageHouse.namesOneHouse(words("Paris Opera"), words("Opera Paryska")) shouldBe true
    StageHouse.namesOneHouse(words("Paris Opera"), words("Opery Paryskiej")) shouldBe true
    StageHouse.namesOneHouse(words("Opera Paryska"), words("Opery Paryskiej")) shouldBe true
    StageHouse.namesOneHouse(words("RBO 26/27"), words("Royal Ballet and Opera")) shouldBe true
    StageHouse.namesOneHouse(words("RB&O"), words("Royal Ballet and Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Metr Opera"), words("Metropolitan Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Metropolitan Opera"), words("Metr Opera")) shouldBe true
    StageHouse.namesOneHouse(words("Met Opera"), words("Met Garden")) shouldBe true
    StageHouse.namesOneHouse(words("ABG"), words("Alpha Beta Gamma")) shouldBe true
    StageHouse.namesOneHouse(words("Alpha Beta Gamma"), words("ABG")) shouldBe true
    StageHouse.namesOneHouse(words("AB"), words("Alpha Beta")) shouldBe true
    StageHouse.namesOneHouse(words("Alpha Beta"), words("AB")) shouldBe true
    StageHouse.namesOneHouse(words("ABC"), words("Alpha Beta")) shouldBe false
    StageHouse.namesOneHouse(Nil, Nil) shouldBe false
  }

  "nameOneHouseAlike" should "need a word in common, not one merely opening the other's" in {
    StageHouse.nameOneHouseAlike(words("Met Opera"), words("Metropolitan Opera")) shouldBe false
    StageHouse.nameOneHouseAlike(words("Met Opera"), words("Met Opera Live")) shouldBe true
    StageHouse.nameOneHouseAlike(words("RBO"), words("Royal Ballet and Opera")) shouldBe true
    StageHouse.nameOneHouseAlike(words("Paris Opera"), words("Pariser Oper")) shouldBe true
    StageHouse.nameOneHouseAlike(words("Royal Shakespeare Company"), words("Royal Ballet and Opera")) shouldBe true
  }

  "abbreviates" should "say yes for one short word and the initials of the other's several, either way" in {
    StageHouse.abbreviates(words("NT Live"), words("National Theatre Live")) shouldBe true
    StageHouse.abbreviates(words("National Theatre Live"), words("NT Live")) shouldBe true
    StageHouse.abbreviates(words("RBO"), words("Royal Ballet & Opera")) shouldBe true
    StageHouse.abbreviates(words("RBO 2026"), words("The Royal Ballet and Opera")) shouldBe true
    StageHouse.abbreviates(words("Royal Shakespeare Company"), words("Royal Ballet & Opera")) shouldBe false
    StageHouse.abbreviates(words("NT Live"), words("National Theatre at Home")) shouldBe false
    StageHouse.abbreviates(words("Metropolitan"), words("Metropolitan Opera")) shouldBe false
    StageHouse.abbreviates(words("R"), words("Royal Ballet")) shouldBe false
    StageHouse.abbreviates(words("ABCDE"), words("A B C D E")) shouldBe false
    StageHouse.abbreviates(words("ABCD"), words("A B C D")) shouldBe true
    StageHouse.abbreviates(words("AB"), words("A B")) shouldBe true
    StageHouse.abbreviates(words("NT"), words("NT")) shouldBe false
    StageHouse.abbreviates(Seq("a1b"), Seq("alpha", "1x", "beta")) shouldBe true
    StageHouse.abbreviates(Seq("alpha", "1x", "beta"), Seq("a1b")) shouldBe true
    StageHouse.abbreviates(Nil, Nil) shouldBe false
  }
}
