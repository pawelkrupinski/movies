package services.titles.billing

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BillingPiecesSpec extends AnyFlatSpec with Matchers {

  "pieces" should "cut a title at a colon, a pipe, or a dash or slash spaced on both sides, blanks out" in {
    BillingPieces.pieces("Somali Film Festival: Lifeline") shouldBe Seq("Somali Film Festival", "Lifeline")
    BillingPieces.pieces("A | B") shouldBe Seq("A", "B")
    BillingPieces.pieces("A - B – C — D / E") shouldBe Seq("A", "B", "C", "D", "E")
    BillingPieces.pieces("A-B") shouldBe Seq("A-B")
    BillingPieces.pieces("A/B") shouldBe Seq("A/B")
    BillingPieces.pieces("A: : B") shouldBe Seq("A", "B")
    BillingPieces.pieces("A") shouldBe Seq("A")
    BillingPieces.pieces("") shouldBe Nil
  }

  it should "leave a season or a bracketed year out" in {
    BillingPieces.pieces("Alien (1979): Cut") shouldBe Seq("Alien", "Cut")
  }

  "segments" should "break at a colon, pipe, bullet, plus, spaced dash or a quotation mark, a bracket read as a pipe" in {
    BillingPieces.segments("A: B") shouldBe BillingPieces.Segments(IndexedSeq("A", "B"), IndexedSeq(":"))
    BillingPieces.segments("A | B • C + D") shouldBe BillingPieces.Segments(IndexedSeq("A", "B", "C", "D"), IndexedSeq("|", "•", "+"))
    BillingPieces.segments("Song Sung Blue- The Music") shouldBe BillingPieces.Segments(IndexedSeq("Song Sung Blue", "The Music"), IndexedSeq("-"))
    BillingPieces.segments("Spider-Man") shouldBe BillingPieces.Segments(IndexedSeq("Spider-Man"), IndexedSeq())
    BillingPieces.segments("A „B” C") shouldBe BillingPieces.Segments(IndexedSeq("A", "B", "C"), IndexedSeq("„", "”"))
    BillingPieces.segments("A \"B\"") shouldBe BillingPieces.Segments(IndexedSeq("A", "B"), IndexedSeq("\"", "\""))
    BillingPieces.segments("A «B»") .parts shouldBe IndexedSeq("A", "B")
    BillingPieces.segments("A “B”") .parts shouldBe IndexedSeq("A", "B")
    BillingPieces.segments("Alien (OmU) tail") shouldBe BillingPieces.Segments(IndexedSeq("Alien", "tail"), IndexedSeq("|"))
    BillingPieces.segments("Alien [OmU]") .breaks shouldBe IndexedSeq("|")
    BillingPieces.segments("A – B — C").breaks shouldBe IndexedSeq("–", "—")
  }

  "work" should "cut a leading strand's piece and a closing one, while a work's title is left" in {
    BillingPieces.work("Kino Konesera: Drugie życie") shouldBe "Drugie życie"
    BillingPieces.work("Japanese Film Club: Your Name") shouldBe "Your Name"
    BillingPieces.work("Tony | Kino Dostępne") shouldBe "Tony"
    BillingPieces.work("Lalka - Kino dla grupy zorg.") shouldBe "Lalka"
    BillingPieces.work("Kino Konesera: Klub: Drugie życie") shouldBe "Drugie życie"
    BillingPieces.work("Alien") shouldBe "Alien"
    BillingPieces.work("Alien: Romulus") shouldBe "Alien: Romulus"
  }

  it should "keep what is no work: a house's or a season's piece, a bracket, a date, a slot, a note" in {
    BillingPieces.work("Kino Konesera: Opening Night") shouldBe "Kino Konesera: Opening Night"
    BillingPieces.work("Kino Konesera: 19th October") shouldBe "Kino Konesera: 19th October"
    BillingPieces.work("Kino Konesera: UA") shouldBe "Kino Konesera: UA"
    BillingPieces.work("Kino Konesera 2026/27: Drugie życie") shouldBe "Kino Konesera 2026/27: Drugie życie"
    BillingPieces.work("Kino Konesera Opera: Drugie życie") shouldBe "Kino Konesera Opera: Drugie życie"
    BillingPieces.work("Godzilla Minus Zero (pokaz nocny): Drugie życie") shouldBe "Godzilla Minus Zero (pokaz nocny): Drugie życie"
    BillingPieces.work("Film Festival - Shorts Social: Alien") shouldBe "Film Festival - Shorts Social: Alien"
    BillingPieces.work("Kino Konesera: Alien (Kino Konesera: x)") shouldBe "Alien (Kino Konesera: x)"
  }

  it should "keep a closing piece that names its own work" in {
    BillingPieces.work("Tony | premiera animacji „Kocie obserwacje”") shouldBe "Tony | premiera animacji „Kocie obserwacje”"
    BillingPieces.work("Tony | Pokaz przedpremierowy PRZEKLEŃSTW NIEWINNOŚCI") shouldBe "Tony | Pokaz przedpremierowy PRZEKLEŃSTW NIEWINNOŚCI"
    BillingPieces.work("Lalka - seans dla grupy zorg.") shouldBe "Lalka - seans dla grupy zorg."
    BillingPieces.work("Tony | Premiera Krajowa") shouldBe "Tony"
    BillingPieces.work("Tony | Seans wyprzedany") shouldBe "Tony"
    BillingPieces.work("Tony | Kino Dostępne | Kino") shouldBe "Tony"
  }

  it should "not cut inside a bracket, a quotation, or at a clock's colon" in {
    BillingPieces.work("Tony (Kino: Dostępne)") shouldBe "Tony (Kino: Dostępne)"
    BillingPieces.work("Tony [Kino: Dostępne]") shouldBe "Tony [Kino: Dostępne]"
    BillingPieces.work("Kino 19:45 Tony") shouldBe "Kino 19:45 Tony"
    BillingPieces.work("\"Kino: Tony\"") shouldBe "\"Kino: Tony\""
    BillingPieces.work("„Kino: Tony”") shouldBe "„Kino: Tony”"
    BillingPieces.work("„Kino” Kino: Tony") shouldBe "Tony"
    BillingPieces.work("Kino 19: Tony") shouldBe "Tony"
    BillingPieces.work("Kino: 19:45") shouldBe "Kino: 19:45"
  }

  "workSpan" should "answer where the work lies" in {
    BillingPieces.workSpan("Kino Konesera: Drugie życie") shouldBe (15, 27)
    BillingPieces.workSpan("Tony | Kino Dostępne") shouldBe (0, 4)
    BillingPieces.workSpan("Alien") shouldBe (0, 5)
    BillingPieces.workSpan("") shouldBe (0, 0)
  }

  "banner" should "be the leading piece a colon or a pipe closes, a title after it" in {
    BillingPieces.banner("Somali Film Festival: Lifeline") shouldBe Some("Somali Film Festival")
    BillingPieces.banner("Somali Film Festival  |  Lifeline") shouldBe Some("Somali Film Festival")
    BillingPieces.banner("Somali Film Festival:") shouldBe None
    BillingPieces.banner("Somali Film Festival: ") shouldBe None
    BillingPieces.banner("Lifeline") shouldBe None
    BillingPieces.banner(": Lifeline") shouldBe None
    BillingPieces.banner("A: B: C") shouldBe Some("A")
  }

  "underAFilmFestival" should "say whether the banner names a film festival" in {
    BillingPieces.underAFilmFestival("Pornfilmfestival: Alien") shouldBe true
    BillingPieces.underAFilmFestival("Alpen Film Festival 2026: Mont Blanc") shouldBe true
    BillingPieces.underAFilmFestival("Alien: Film Festival") shouldBe false
    BillingPieces.underAFilmFestival("Film Festival") shouldBe false
    BillingPieces.underAFilmFestival("Alien: Romulus") shouldBe false
  }

  "billsAFilmFestival" should "say yes for a festival's own name, its edition's year and touring name aside" in {
    BillingPieces.billsAFilmFestival("Alpen Film Festival 2026") shouldBe true
    BillingPieces.billsAFilmFestival("Freeride Filmfestival 2026 - Cinema Edition") shouldBe true
    BillingPieces.billsAFilmFestival("Freeride Filmfestival 2026 - 3") shouldBe true
    BillingPieces.billsAFilmFestival("Festiwal Filmowy Kino Lato") shouldBe true
    BillingPieces.billsAFilmFestival("Festival de Cine de Sitges") shouldBe true
    BillingPieces.billsAFilmFestival("Alpen Film Festival") shouldBe true
    BillingPieces.billsAFilmFestival("Alpen Film Festival 2026 - Cinema Edition - Tour") shouldBe true
    BillingPieces.billsAFilmFestival("Alpen Film Festival 2026 - 2026 Extra") shouldBe false
  }

  it should "say no for a work billed under or beside the festival, an article in its name, or no festival" in {
    BillingPieces.billsAFilmFestival("Alpen Film Festival 2026: Mont Blanc") shouldBe false
    BillingPieces.billsAFilmFestival("Fargo - Purbeck Film Festival") shouldBe false
    BillingPieces.billsAFilmFestival("How I Started A Film Festival") shouldBe false
    BillingPieces.billsAFilmFestival("The Alpen Film Festival") shouldBe false
    BillingPieces.billsAFilmFestival("Festival Express") shouldBe false
    BillingPieces.billsAFilmFestival("Alpen Film Festival 2026 - Cinema Edition x") shouldBe false
    BillingPieces.billsAFilmFestival("Alien") shouldBe false
    BillingPieces.billsAFilmFestival("") shouldBe false
  }

  "programmeSlot" should "name a slot whose every other piece is a festival's or season's banner" in {
    BillingPieces.programmeSlot("Unrestricted View Horror Film Festival 2026: Opening Night") shouldBe Some("Opening Night")
    BillingPieces.programmeSlot("Opening Night | Summer Season") shouldBe Some("Opening Night")
    BillingPieces.programmeSlot("Closing Gala - Edinburgh Festival") shouldBe Some("Closing Gala")
    BillingPieces.programmeSlot("Festival: Shorts Programme") shouldBe Some("Shorts Programme")
    BillingPieces.programmeSlot("Festival: Secret Screening") shouldBe Some("Secret Screening")
    BillingPieces.programmeSlot("Festival: Surprise Film") shouldBe Some("Surprise Film")
    BillingPieces.programmeSlot("Festival: Mystery Screening") shouldBe Some("Mystery Screening")
    BillingPieces.programmeSlot("Festiwal: Gala otwarcia") shouldBe Some("Gala otwarcia")
    BillingPieces.programmeSlot("Festiwal: Pokaz zamknięcia") shouldBe Some("Pokaz zamknięcia")
    BillingPieces.programmeSlot("Festiwal: Seans niespodzianka") shouldBe Some("Seans niespodzianka")
    BillingPieces.programmeSlot("Filmfest: Eröffnungsfilm") shouldBe Some("Eröffnungsfilm")
    BillingPieces.programmeSlot("Filmfest: Abschlussgala") shouldBe Some("Abschlussgala")
    BillingPieces.programmeSlot("Filmfest: Überraschungsfilm") shouldBe Some("Überraschungsfilm")
    BillingPieces.programmeSlot("Festival: Sesión inaugural") shouldBe Some("Sesión inaugural")
    BillingPieces.programmeSlot("Festival: Gala de clausura") shouldBe Some("Gala de clausura")
    BillingPieces.programmeSlot("Festival: Película sorpresa") shouldBe Some("Película sorpresa")
  }

  it should "name nothing without a banner, with a lone slot, a piece that is no banner, or a longer piece" in {
    BillingPieces.programmeSlot("Festival | Season | Opening Night") shouldBe Some("Opening Night")
    BillingPieces.programmeSlot("Opening Night") shouldBe None
    BillingPieces.programmeSlot("Opening Night: Alien") shouldBe None
    BillingPieces.programmeSlot("Festival: Opening Night: Alien") shouldBe None
    BillingPieces.programmeSlot("Festival: Opening Night Party") shouldBe None
    BillingPieces.programmeSlot("Festival") shouldBe None
    BillingPieces.programmeSlot("Festival: Alien") shouldBe None
    BillingPieces.programmeSlot("Prefestival: Opening Night") shouldBe None
    BillingPieces.programmeSlot("Festivalx: Opening Night") shouldBe None
    BillingPieces.programmeSlot("") shouldBe None
  }

  it should "read each banner word on its own" in {
    Seq("festival", "festivals", "fest", "festiwal", "festiwalu", "filmfest", "filmfestival", "festspiele", "season", "sezon", "sezonu", "series", "ciclo",
      "muestra", "semana", "week", "tydzień", "edition", "edycja", "edycji").foreach { word =>
      withClue(word)(BillingPieces.programmeSlot(s"$word: Opening Night") shouldBe Some("Opening Night"))
    }
  }

  "billsASet" should "see the word zestaw" in {
    BillingPieces.billsASet("Zestaw filmów") shouldBe true
    BillingPieces.billsASet("zestaw") shouldBe true
    BillingPieces.billsASet("Zestawy") shouldBe false
    BillingPieces.billsASet("Alien") shouldBe false
  }

  "quotesSeveral" should "need two quoted works" in {
    BillingPieces.quotesSeveral("„Bestia” i „Cud nad Wisłą”") shouldBe true
    BillingPieces.quotesSeveral("\"Bestia\" \"Cud\"") shouldBe true
    BillingPieces.quotesSeveral("“Bestia” “Cud”") shouldBe true
    BillingPieces.quotesSeveral("„Bestia” „Cud” „Zew”") shouldBe true
    BillingPieces.quotesSeveral("„Bestia”") shouldBe false
    BillingPieces.quotesSeveral("Bestia") shouldBe false
  }

  "quotesSeveralDated" should "need two dated works too" in {
    BillingPieces.quotesSeveralDated("„Bestia” (1917), „Cud nad Wisłą” (1921)") shouldBe true
    BillingPieces.quotesSeveralDated("„Bestia” (1817), „Cud nad Wisłą” (2021)") shouldBe true
    BillingPieces.quotesSeveralDated("„Bestia” (1917), „Cud nad Wisłą”") shouldBe false
    BillingPieces.quotesSeveralDated("„Bestia” (1717), „Cud nad Wisłą” (1721)") shouldBe false
    BillingPieces.quotesSeveralDated("„Bestia” (2117), „Cud nad Wisłą” (2121)") shouldBe false
    BillingPieces.quotesSeveralDated("„Bestia” (1917), „Cud” (1921), „Zew” (1930)") shouldBe true
    BillingPieces.quotesSeveralDated("„Bestia” (1917)") shouldBe false
  }

  "quotesTwoJoined" should "need two quoted works joined by a conjunction, closing the billing" in {
    BillingPieces.quotesTwoJoined("„Mieszkanie” i „Owoce rajskich drzew spożywamy”") shouldBe true
    BillingPieces.quotesTwoJoined("MAF: \"Obcy\" oraz \"Milcząca Przyjaciółka\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" und \"B\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" and \"B\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" & \"B\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" et \"B\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" y \"B\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" e \"B\"") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" i \"B\"...") shouldBe true
    BillingPieces.quotesTwoJoined("\"A\" i \"B\" extra") shouldBe false
    BillingPieces.quotesTwoJoined("\"A\" \"B\"") shouldBe false
    BillingPieces.quotesTwoJoined("\"A\" i B") shouldBe false
    BillingPieces.quotesTwoJoined("\"A\" ii \"B\"") shouldBe false
  }

  "dashedPair" should "see exactly two segments a dash joins" in {
    BillingPieces.dashedPair("LÍDA BAAROVÁ – DOOMED BEAUTY") shouldBe true
    BillingPieces.dashedPair("A - B") shouldBe true
    BillingPieces.dashedPair("A — B") shouldBe true
    BillingPieces.dashedPair("A: B") shouldBe false
    BillingPieces.dashedPair("A - B - C") shouldBe false
    BillingPieces.dashedPair("A - B: C") shouldBe false
    BillingPieces.dashedPair("A - ") shouldBe false
    BillingPieces.dashedPair("A") shouldBe false
    BillingPieces.dashedPair("A- B") shouldBe true
  }

  "listsWorks" should "need three capitalised works of two words, a comma between each, in one segment" in {
    BillingPieces.listsWorks("Retro - An Undiscovered World, Running High, Carrying Dreams: The Weight Between") shouldBe true
    BillingPieces.listsWorks("Big Bear, Big Tiger, Big Cat") shouldBe true
    BillingPieces.listsWorks("Big Bear, Big Tiger") shouldBe false
    BillingPieces.listsWorks("Big Bear, Big Tiger, Cat") shouldBe false
    BillingPieces.listsWorks("Big Bear, Big Tiger, big cat") shouldBe false
    BillingPieces.listsWorks("Big Bear, Big Tiger, ,") shouldBe false
    BillingPieces.listsWorks("Big Bear, Big Tiger: Big Cat") shouldBe false
    BillingPieces.listsWorks("Big Bear, Big Tiger, Big Cat, Big Dog") shouldBe true
    BillingPieces.listsWorks("") shouldBe false
  }

  "Delimiter and SegmentBreak" should "be the shared patterns" in {
    BillingPieces.Delimiter.pattern should include("[:|]")
    BillingPieces.Quoted.findFirstMatchIn("x „Bestia” y").map(_.group(1)) shouldBe Some("Bestia")
  }
}
