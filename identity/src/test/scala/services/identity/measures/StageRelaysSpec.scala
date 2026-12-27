package services.identity.measures

import java.time.LocalDate

import models.TmdbId
import services.identity.vocabulary.ListingDating
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How a stage house's relay is billed, read as pure measures over a listing's and a film's titles: one broadcast two
 *  records hold, a banner and the house it names, the stage work a title bills, the art a billing names. */
class StageRelaysSpec extends AnyFlatSpec with Matchers {
  private val broadcastDay = LocalDate.of(2026, 11, 10)
  private def carmen       = StageWorks.resolver.named(IdentityMeasures.key("Carmen"))

  "the order of one broadcast's records" should "put the season's own first, then the one IMDb holds, then the lower id" in {
    StageRelays.broadcastRecordOrder(TmdbId(5), Film("Royal Ballet & Opera 2026/27: Carmen", imdbNumber = 7)) shouldBe ((0, 0, TmdbId(5)))
    StageRelays.broadcastRecordOrder(TmdbId(5), Film("Royal Ballet & Opera 2026/27: Carmen")) shouldBe ((0, 1, TmdbId(5)))
    StageRelays.broadcastRecordOrder(TmdbId(5), Film("Royal Opera House: Carmen", imdbNumber = 7)) shouldBe ((1, 0, TmdbId(5)))
    StageRelays.broadcastRecordOrder(TmdbId(5), Film("Royal Opera House: Carmen")) shouldBe ((1, 1, TmdbId(5)))
  }

  "two records" should "be one broadcast when one house's record of one work aired the same day, however many works and houses each names" in {
    val opera = Film("Royal Opera House: Carmen", released = Some(broadcastDay))
    val ballet = Film("Royal Ballet & Opera 2026/27: Carmen", released = Some(broadcastDay))
    StageRelays.sameBroadcast(opera, ballet) shouldBe true
    StageRelays.sameBroadcast(opera, ballet.copy(released = Some(broadcastDay.plusDays(1)))) shouldBe false
    StageRelays.sameBroadcast(opera, ballet.copy(released = None)) shouldBe false
    StageRelays.sameBroadcast(opera, Film("Royal Ballet & Opera 2026/27: Tosca", released = Some(broadcastDay))) shouldBe false
    StageRelays.sameBroadcast(opera, Film("The Metropolitan Opera: Carmen", released = Some(broadcastDay))) shouldBe false
    // one work among several, one house among several, each side
    val several = Film("Royal Opera House: Carmen", alternativeTitles = Seq("Paris Opera: Carmen", "Tosca"), released = Some(broadcastDay))
    val others  = Film("Royal Ballet & Opera 2026/27: Carmen", alternativeTitles = Seq("The Metropolitan Opera: Carmen"), released = Some(broadcastDay))
    StageRelays.sameBroadcast(several, ballet) shouldBe true
    StageRelays.sameBroadcast(opera, others) shouldBe true
    StageRelays.sameBroadcast(several, others) shouldBe true
  }

  "a stage work's billing" should "name the work whole or after a house's word, and never one a title only opens with" in {
    StageRelays.billedIn("Carmen", seasonNamed = false, housed = false) shouldBe carmen
    StageRelays.billedIn("Opera-Carmen", seasonNamed = false, housed = true) shouldBe carmen
    StageRelays.billedIn("Opera-Carmen", seasonNamed = false, housed = false) shouldBe empty
    StageRelays.billedIn("Carmen Zzzz", seasonNamed = false, housed = false) shouldBe empty
    StageRelays.billedIn("Carmen Zzzz", seasonNamed = true, housed = false) shouldBe carmen
    // a broadcast's year shortened behind the work is no part of it; a full year, a number or a word of two letters is
    StageRelays.billedIn("Carmen 27", seasonNamed = false, housed = false) shouldBe carmen
    StageRelays.billedIn("Carmen 2026", seasonNamed = false, housed = false) shouldBe empty
    StageRelays.billedIn("Carmen a1", seasonNamed = false, housed = false) shouldBe empty
    StageRelays.billedIn("Carmen zz", seasonNamed = false, housed = false) shouldBe empty
  }

  "the stage works a title bills" should "read a short season, a house's word and an unclosed bracket as what lets a work end a piece" in {
    StageRelays.stageWorksBilled(Seq("Zzzz Carmen")) shouldBe empty
    StageRelays.stageWorksBilled(Seq("Zzzz Carmen", "Opera Live")) shouldBe carmen
    StageRelays.stageWorksBilled(Seq("Zzzz Carmen", "Yyyy")) shouldBe empty
    StageRelays.stageWorksBilled(Seq("EVENTOS 26-27 Zzzz Carmen")) shouldBe carmen
    StageRelays.stageWorksBilled(Seq("Zzzz Carmen", "EVENTOS 26-27")) shouldBe carmen
    StageRelays.stageWorksBilled(Seq("Zzzz Carmen", "EVENTOS 26-28")) shouldBe empty
    StageRelays.stageWorksBilled(Seq("Zzzz Carmen", "EVENTOS 24/7")) shouldBe empty
    StageRelays.stageWorksBilled(Seq("Opera: Tosca [Carmen")) should contain allElementsOf carmen
  }

  "a title" should "name a house or a relay when any of the titles does" in {
    StageRelays.namesAHouseOrRelay(Seq("Zzzz", "NT Live: Hamlet")) shouldBe true
    StageRelays.namesAHouseOrRelay(Seq("Zzzz", "Yyyy")) shouldBe false
  }

  "the stage works a title bills, read with the venue's own title" should "find one the venue's own title names beside the billed titles" in {
    StageRelays.billsStageWork(Seq("Zzzz"), "Carmen") shouldBe true
    StageRelays.billsStageWork(Seq("Zzzz"), "Yyyy") shouldBe false
    StageRelays.billsStageWork(Seq("Zzzz", "Yyyy"), "Yyyy") shouldBe false
  }

  "the art a billing names" should "keep the works of that art, and all of them when it names both, neither, or none of that art" in {
    val dance  = StageWorkId("Q59810")
    val opera  = StageWorkId("Q185968")
    val both   = Set(dance, opera)
    StageWorks.resolver.dance(dance) shouldBe true
    StageWorks.resolver.dance(opera) shouldBe false
    StageRelays.ofItsArt(MeasuredListing("Zzzz (OPERA LIVE)"), both) shouldBe Set(opera)
    StageRelays.ofItsArt(MeasuredListing("Zzzz (BALLET LIVE)"), both) shouldBe Set(dance)
    StageRelays.ofItsArt(MeasuredListing("Ballet Zzzz Live"), both) shouldBe Set(dance)
    StageRelays.ofItsArt(MeasuredListing("Royal Ballet & Opera: Zzzz"), both) shouldBe both
    StageRelays.ofItsArt(MeasuredListing("Zzzz"), both) shouldBe both
    StageRelays.ofItsArt(MeasuredListing("Zzzz (OPERA LIVE)"), Set(dance)) shouldBe Set(dance)
  }

  "a listing's banner" should "open under the record's own when both spell it the same, abbreviate it or initial it, and neither is an edition" in {
    def opens(listing: String, film: String) = StageRelays.opensUnderItsBanner(MeasuredListing(listing), Film(film))
    opens("Zzzz Live: Hamlet", "Zzzz Live: Othello") shouldBe true
    opens("NT Live: Hamlet", "National Theatre Live: Othello") shouldBe true
    opens("NT Encore: Hamlet", "National Theatre Live: Othello") shouldBe true
    opens("NTL: Hamlet", "National Theatre Live: Othello") shouldBe true
    opens("N: Hamlet", "National Theatre Live: Othello") shouldBe false
    opens("Zzzz: Hamlet", "National Theatre Live: Othello") shouldBe false
    opens("Opera: Hamlet", "Opera Theatre Live: Othello") shouldBe false
    opens("Hamlet", "National Theatre Live: Othello") shouldBe false
    opens("NT Live: Hamlet", "Othello") shouldBe false
    opens("Directors Cut: Finals", "Directors Cut: Semis") shouldBe false
  }

  "a listing's banner naming a house" should "name the record's house by any of its houses, and one naming none by its one stage work" in {
    def names(listing: String, film: Film) = StageRelays.bannerNamesItsHouse(MeasuredListing(listing), film)
    names("Paris Opera: Giselle", Film("Royal Opera House: Giselle", alternativeTitles = Seq("The Paris Opera: Giselle"))) shouldBe true
    names("Paris Opera: Giselle", Film("Royal Opera House: Giselle")) shouldBe false
    names("OPERA-PARSIFAL", Film("Parsifal")) shouldBe true
    names("Parsifal", Film("Parsifal")) shouldBe false
  }

  "a relay's fragments" should "split the house's from the work's words of four letters or more and the works they name" in {
    val relay = StageRelays.Relay.of(Seq("Metropolitan Opera: Abcd Carmen"))
    relay.workWords shouldBe Set("abcd", "carmen")
    relay.workIds should contain allElementsOf carmen
    relay.houses shouldBe Seq(Seq("metropolitan", "opera"))
    StageRelays.Relay.of(Seq("Royal Ballet: Screen Zzz Yyyy")).workWords shouldBe Set("yyyy")
  }

  "a record" should "bill another work than a relay's when it shares none of its work words, works or whole fragments" in {
    def another(listing: MeasuredListing, film: Film) = StageRelays.namesAnotherWork(listing, film)
    another(MeasuredListing("Royal Opera House: Zzzzwork"), Film("Royal Opera House: Yyyywork")) shouldBe true
    another(MeasuredListing("Royal Opera House: Zzzzwork"), Film("Royal Opera House: Zzzzwork")) shouldBe false
    another(MeasuredListing("Zzzzwork"), Film("Yyyywork")) shouldBe false
    another(MeasuredListing("Royal Opera House"), Film("Yyyywork")) shouldBe false
    // the work named in another language, one of two the relay names
    val twoWorks = MeasuredListing("Royal Opera House: Dziadek do orzechów", rawTitle = Some("Royal Opera House: Carmen"))
    another(twoWorks, Film("Royal Opera House: The Nutcracker")) shouldBe false
    another(twoWorks, Film("Royal Opera House: Tosca")) shouldBe true
    // the relay's work a whole fragment of the record
    another(MeasuredListing("Royal Opera House: Zzzz Yyyy"), Film("Royal Opera House: Zzzz-Yyyy")) shouldBe false
  }

  "a relay's work not named by any stage work" should "be another work, but no stage work's" in {
    val unnamed = MeasuredListing("Royal Opera House: Zzzzwork")
    StageRelays.namesAnotherWork(unnamed, Film("Royal Opera House: Yyyywork")) shouldBe true
    StageRelays.namesAnotherStageWork(unnamed, Film("Royal Opera House: Yyyywork")) shouldBe false
    StageRelays.namesAnotherStageWork(MeasuredListing("Royal Opera House: Carmen"), Film("Royal Opera House: Yyyywork")) shouldBe true
  }

  "a record of the house's own staging" should "be a recording two seasons old at most, and never the season's own, a season's or an undated one" in {
    val listing = MeasuredListing("Paris Opera: Carmen 2026/27")
    def recording(film: Film, of: MeasuredListing = listing) = StageRelays.itsHousesRecording(of, film)
    listing.seasonYear shouldBe Some(2026)
    recording(Film("Opéra national de Paris: Carmen", year = Some(2024))) shouldBe true
    recording(Film("Opéra national de Paris: Carmen", year = Some(2025))) shouldBe true
    recording(Film("Opéra national de Paris: Carmen", year = Some(2023))) shouldBe false
    recording(Film("Opéra national de Paris: Carmen", year = Some(2026))) shouldBe false
    recording(Film("Opéra national de Paris: Carmen")) shouldBe false
    recording(Film("Opéra national de Paris 2025/26: Carmen", year = Some(2025))) shouldBe false
    recording(Film("Royal Opera House: Carmen", year = Some(2025))) shouldBe false
    recording(Film("Opéra national de Paris: Carmen", year = Some(2025)), MeasuredListing("Paris Opera: Carmen")) shouldBe false
    recording(Film("Opéra national de Paris: Carmen", year = Some(2025)), MeasuredListing("Opera: Carmen 2026/27")) shouldBe false
  }

  "a record billing the listing's work under the listing's own house" should "need the banner to name the house and the editions and numbers to agree" in {
    def under(listing: String, film: String, houses: (String, String)*) =
      StageRelays.billsUnderItsHouse(MeasuredListing(listing), Film(film), BannerHouses(houses.toMap))
    under("NT Live: Hamlet", "NT Live: Hamlet") shouldBe true
    under("NT Live: Hamlet", "National Theatre Live: Hamlet") shouldBe true
    // learned to be the house, named by its initials, however many of them
    under("NT Encore: Hamlet", "National Theatre Live: Hamlet", "ntencore" -> "nationaltheatrelive") shouldBe true
    under("NTL Encore: Hamlet", "National Theatre Live: Hamlet", "ntlencore" -> "nationaltheatrelive") shouldBe true
    under("N Encore: Hamlet", "National Theatre Live: Hamlet", "nencore" -> "nationaltheatrelive") shouldBe false
    // learned to be the house, naming a word of it of three letters or more, either way round
    under("Met Zzzz: Hamlet", "Metropolitan Opera Zzzz: Hamlet", "metzzzz" -> "metropolitanoperazzzz") shouldBe true
    under("Metropolitan Yyyy: Hamlet", "Met Yyyy: Hamlet", "metropolitanyyyy" -> "metyyyy") shouldBe true
    // another number, or a banner of edition words alone, is no house
    under("Worlds 25: Hamlet", "Worlds 26: Hamlet", "worlds25" -> "worlds26") shouldBe false
    under("Das Boot - Director s Cut", "Das Boot - Directors Cut") shouldBe false
    under("Zzzz Cut: Das Boot", "Zzzz Cut: Das Boot") shouldBe true
    // a season's record is a season-free listing's only when its banner spells two words of the record's house
    under("Royal Ballet and Opera: Carmen", "Royal Ballet & Opera 2026/27: Carmen", "royalballetandopera" -> "royalballetopera") shouldBe true
    under("Paris Opera: Carmen", "The Metropolitan Opera 2026/27: Carmen", "parisopera" -> "themetropolitanopera") shouldBe false
    under("Royal Opera: Carmen", "Royal Ballet & Opera 2026/27: Carmen", "royalopera" -> "royalballetopera") shouldBe true
  }

  "a season production met only through a work named in two languages" should "need the banners to share a word of four letters or more that is no number" in {
    def meets(listing: String, film: String) = StageRelays.namesSeasonProduction(MeasuredListing(listing), Film(film))
    meets("Gala 2026-2027: Jezioro łabędzie", "Gala 2026/27: Swan Lake") shouldBe true
    meets("Mp3x 2026-2027: Jezioro łabędzie", "Mp3x 2026/27: Swan Lake") shouldBe true
    meets("Zz 2026-2027: Jezioro łabędzie", "Zz 2026/27: Swan Lake") shouldBe false
    meets("The 2026-2027: Jezioro łabędzie", "The 2026/27: Swan Lake") shouldBe false
    meets("Zzqq 2026-2027: Jezioro łabędzie", "Yyxx 2026/27: Swan Lake") shouldBe false
  }

  "a relay's fragments" should "keep a bracket's neighbours apart and a word of letters and digits" in {
    StageRelays.Relay.of(Seq("Abcdef(Metropolitan Opera)Ghijkl")).workWords shouldBe Set("abcdef", "ghijkl")
    StageRelays.Relay.of(Seq("Metropolitan Opera: Abc1def 2026")).workWords shouldBe Set("abc1def")
  }

  "a record of another production than the stage house's relay the listing screens" should "be another house's, or one dated away from the season" in {
    val screening = ListingDating(screenedSeason = Some(2026))
    def another(listing: String, film: Film, country: Option[String] = None) =
      StageRelays.anotherProduction(MeasuredListing(listing, dating = screening), film, country)
    val met = (year: Int) => Film("The Metropolitan Opera: Macbeth", year = Some(year))
    val scala = (year: Option[Int]) => Film("La Scala Ballet: Notre-Dame de Paris", year = year)
    // a cinema season's banner bills other houses' records of its own season only, in the country that bills it so
    another("RBO Cinema Season 2026-27: Macbeth", met(2025), Some("GB")) shouldBe true
    another("RBO Cinema Season 2026-27: Macbeth", met(2026), Some("GB")) shouldBe false
    another("RBO Cinema Season 2026-27: Macbeth", met(2026), None) shouldBe true
    // one banner of a season and one naming another house: the season's banner holds
    another("RBO Cinema Season 2026-27: Macbeth | Paris Opera: Macbeth", met(2026), Some("GB")) shouldBe false
    // a banner naming a house in particular beside one naming none is a house in particular
    another("Paris Opera Ballet: Ballet - Notre-Dame de Paris", scala(Some(2025))) shouldBe true
    // a banner naming no house in particular: only a record dated away from the season is another production
    another("Ballet - Notre-Dame de Paris", scala(None)) shouldBe false
    another("Ballet - Notre-Dame de Paris", scala(Some(2025))) shouldBe false
    another("Ballet - Notre-Dame de Paris", scala(Some(2013))) shouldBe true
  }

  "a banner billing the record's house" should "be the house by its words alone, by a long word it holds or a short one it is held by" in {
    def under(listing: String, film: String, houses: (String, String)*) =
      StageRelays.billsUnderItsHouse(MeasuredListing(listing), Film(film), BannerHouses(houses.toMap))
    under("NT: Hamlet", "NT: Hamlet") shouldBe true
    under("Met: Hamlet", "Metropolitan Opera: Hamlet", "met" -> "metropolitanopera") shouldBe true
    under("Metropolitan: Hamlet", "Met: Hamlet", "metropolitan" -> "met") shouldBe true
    under("Director's Cut: Das Boot", "Director's Cut: Das Boot") shouldBe false
  }

  "a listing's banner" should "open under the record's when either of the listing's titles does" in {
    StageRelays.opensUnderItsBanner(MeasuredListing("Zzzz Live: Hamlet", rawTitle = Some("Other: Hamlet")), Film("Zzzz Live: Othello")) shouldBe true
  }

  "the stage works a title bills, read with the venue's own title" should "find one among several titles by the venue's own" in {
    StageRelays.billsStageWork(Seq("Zzzz", "Yyyy"), "Carmen") shouldBe true
    StageRelays.billsStageWork(Seq("Carmen", "Zzzz"), "Yyyy") shouldBe true
  }
}
