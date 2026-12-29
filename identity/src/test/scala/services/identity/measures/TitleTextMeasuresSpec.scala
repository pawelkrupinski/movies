package services.identity.measures

import org.scalatest.funsuite.AnyFunSuite
import services.identity.measures.TitleTextMeasures.*

class TitleTextMeasuresSpec extends AnyFunSuite {

  test("spansIn: no billing names no span, and a title only a stray word of the billings is no span") {
    val films = Seq(Film("Alien"), Film("Aliens"), Film("The"))
    assert(spansIn(Nil, films) == Nil)
    assert(spansIn(Seq(Seq("alien", "x"), Seq("alien", "y")), films) == Seq(Seq("alien")))
    assert(spansIn(Seq(Seq("alien", "x"), Seq("y", "z")), films) == Nil)
    assert(spansIn(Seq(Seq("aliens")), films) == Seq(Seq("aliens")))
  }

  test("namedWithinAnother: the film's whole run must sit inside a strictly longer title of another candidate") {
    val own    = Seq(Seq("najlepsi", "przyjaciele"))
    val longer = Seq(Seq("kacper", "i", "emma", "najlepsi", "przyjaciele"))
    assert(namedWithinAnother(own, Seq(own, longer)))
    assert(!namedWithinAnother(own, Seq(own)))
    assert(!namedWithinAnother(Nil, Seq(longer)))
    assert(!namedWithinAnother(own ++ Seq(Seq("zupelnie", "inny")), Seq(own, longer)))
    assert(namedWithinAnother(own, Seq(own, Seq(Seq("najlepsi", "przyjaciele", "x")), Seq(Seq("inne")))))
    assert(!namedWithinAnother(own, Seq(own, Seq(Seq("kacper", "przyjaciele")))))
  }

  test("countedWords keeps numbers and words longer than three letters, never a year") {
    assert(countedWords("Up 3 1986 Film a1b abc abcd") == Seq("3", "film", "abcd"))
    assert(sharedWords("Rocky 3 Film", "Film Rocky 3 x") == 3)
    assert(sharedWords("Up 1986", "Up 1986") == 0)
    assert(shareAWord("Alien Film", "Film Noir"))
    assert(!shareAWord("Alien", "Noir"))
  }

  test("cognateOf: as many words, two or more, each at most half re-spelt") {
    assert(cognateOf("Mein Opa der Bankräuber", "Mijn Opa de Bankrover"))
    assert(cognateOf("Opa Bankräuber", "Opa Bankrover"))
    assert(!cognateOf("Opa", "Opa"))
    assert(!cognateOf("Opa Bankräuber", "Opa Bankrover Film"))
    assert(!cognateOf("Mein Opa", "Zzzzzzz Opa"))
    assert(cognateOf("Opa abcd", "Opa abcdefg"))
    assert(!cognateOf("Opa abcd", "Opa abcdefghij"))
  }

  test("bracketedRuntime: one value in brackets marked as minutes, else none") {
    assert(bracketedRuntime(Seq("Film (97’)")).contains(97))
    assert(bracketedRuntime(Seq("Film [120 min]", "Other (120 mins.)")).contains(120))
    assert(bracketedRuntime(Seq("Film (97')", "Film (98')")).isEmpty)
    assert(bracketedRuntime(Seq("Film (00')")).isEmpty)
    assert(bracketedRuntime(Seq("Film 97'")).isEmpty)
  }

  test("billsAPrint reads a 16, 35 or 70 mm gauge only") {
    assert(billsAPrint("Vertigo (35mm)"))
    assert(billsAPrint("Vertigo on 70 mm"))
    assert(!billsAPrint("Vertigo 135mm"))
    assert(!billsAPrint("Vertigo 25mm"))
  }

  test("editionOf: a later record carrying the work's title as a piece, none carrying it whole") {
    val work = Film("Nosferatu", year = Some(1922))
    assert(editionOf(Film("Nosferatu: A Symphony of Horror", year = Some(2023)), work))
    assert(editionOf(Film("Nosferatu: A Symphony of Horror", year = Some(1922)), work))
    assert(!editionOf(Film("Nosferatu: A Symphony of Horror", year = Some(1921)), work))
    assert(!editionOf(Film("Nosferatu: A Symphony of Horror", year = Some(2023)), Film("Nosferatu")))
    assert(!editionOf(Film("Nosferatu: A Symphony of Horror"), work))
    assert(!editionOf(Film("Nosferatu: A Symphony of Horror", originalTitle = Some("Nosferatu"), year = Some(2023)), work))
    assert(!editionOf(Film("Dracula", year = Some(2023)), work))
    assert(editionOf(Film("Nosferatu: A Symphony of Horror", originalTitle = Some("Zupelnie inny"), year = Some(2023)), work))
  }

  test("editionOf: a decorated title is an edition, a whole one is not") {
    val work = Film("Nosferatu", year = Some(1922))
    assert(editionOf(Film("Nosferatu Live", year = Some(2023)), work))
    assert(!editionOf(Film("Nosferatu (4K Restoration)", year = Some(2023)), work))
  }

  test("editionOf: a record carrying the work's title as a delimited piece (segment) is an edition, as one carrying it undelimited (decorated)") {
    val work = Film("Nosferatu", year = Some(1922))
    assert(IdentityMeasures.titleRelation(MeasuredListing("Nosferatu - Live"), work).value == "segment")
    assert(editionOf(Film("Nosferatu - Live", year = Some(2023)), work))
    assert(IdentityMeasures.titleRelation(MeasuredListing("Nosferatu Live"), work).value == "decorated")
    assert(editionOf(Film("Nosferatu Live", year = Some(2023)), work))
  }

  test("withoutPossessives drops a possessive after a letter, straight or curly, and no other 's") {
    assert(withoutPossessives("Andre Rieu's Concert") == "Andre Rieu Concert")
    assert(withoutPossessives("Andre Rieu\u2019s Concert") == "Andre Rieu Concert")
    assert(withoutPossessives("Andre Rieu’S Concert") == "Andre Rieu Concert")
    assert(withoutPossessives("Schindlers List") == "Schindlers List")
    assert(withoutPossessives("Plain") == "Plain")
    assert(withoutPossessives("1's") == "1's")
    assert(withoutPossessives("Rieu's") == "Rieu")
    assert(withoutPossessives("Rieu’s") == "Rieu")
    val bare = "Schindlers List"
    assert(withoutPossessives(bare) eq bare)   // a title with no apostrophe skips the regex and is handed back as it came
  }

  test("withoutPossessives reads every apostrophe from the first after a letter on, whichever comes first") {
    assert(withoutPossessives("A's") == "A")
    assert(withoutPossessives("'s") == "'s")
    assert(withoutPossessives("Bob'sy") == "Bob'sy")
    // an apostrophe opening the title, or one that is no possessive, leaves the later ones read
    assert(withoutPossessives("’Twas Santa’s Night") == "’Twas Santa Night")
    assert(withoutPossessives("'Twas Santa's Night") == "'Twas Santa Night")
    assert(withoutPossessives("Rock'n'Roll's Best") == "Rock'n'Roll Best")
    // the curly and the straight, either first
    assert(withoutPossessives("Ma’ Rainey's Black Bottom") == "Ma’ Rainey Black Bottom")
    assert(withoutPossessives("Ma' Rainey’s Black Bottom") == "Ma' Rainey Black Bottom")
    assert(withoutPossessives("Rieu's Rieu’s") == "Rieu Rieu")
    assert(withoutPossessives("’Twas Santa’s Night's") == "’Twas Santa Night")
    assert(withoutPossessives("'Twas Santa's Night’s") == "'Twas Santa Night")
    // from the FIRST of each kind
    assert(withoutPossessives("Bob's Mum's Kitchen") == "Bob Mum Kitchen")
    assert(withoutPossessives("Bob’s Mum’s Kitchen") == "Bob Mum Kitchen")
  }

  test("keys fold accents, possessives and spellings") {
    assert(key("Andre Rieu's Café!") == "andrerieucafe")
    assert(latinKey("Потяг «Червона Рута»") == "potyagchervonaruta")
    assert(latinKey("Gżegżółka") == key("Gżegżółka"))
    // upper-case Cyrillic transliterated as its lower case, the Latin beside it keyed as `key` keys it
    assert(latinKey("ПОТЯГ Червона Рута") == "potyagchervonaruta")
    assert(latinKey("Andre Rieu's Потяг") == "andrerieupotyag")
    assert(latinKey("ÉTÉ Ёлка") == "eteyolka")
    assert(latinKey("Andre Rieu's Café!") == key("Andre Rieu's Café!"))
    assert(spellingKey("Sinn & Sinnlichkeit") == spellingKey("Sinn und Sinnlichkeit"))
    assert(spellingKey("Music & Lyrics") == "musicandlyrics")
    assert(spellingKey("Der Rhein fließt") == spellingKey("DER RHEIN FLIESST"))
    assert(spellingKey("Fließt") == "fliesst")
    assert(sharpSKey("Der Rhein fließt") == sharpSKey("DER RHEIN FLIESST"))
    assert(sharpSKey("STRAẞE") == key("STRASSE"))
    assert(sharpSKey("A & B") == key("A & B"))
  }

  test("TitleForm reads its & and ß even as the first letter, its parts, article and gloss") {
    assert(TitleForm("&x").ampersand)
    assert(!TitleForm("x").ampersand)
    assert(TitleForm("ßx").sharpS)
    assert(TitleForm("Sinn & Sinnlichkeit").ampersand)
    assert(TitleForm("Straße").sharpS)
    assert(!TitleForm("x").sharpS)
    assert(TitleForm("Diuna: Część trzecia").partKey == "diunaczesc3")
    assert(TitleForm("Diuna").partKey.isEmpty)
    assert(TitleForm("Das Camp der Verlorenen").afterArticle.contains(Seq("camp", "der", "verlorenen")))
    assert(TitleForm("Camp").afterArticle.isEmpty)
    assert(TitleForm("TKT (T'inquiète)").unglossedKey.contains("tkt"))
    assert(TitleForm("Foo (…)").unglossedKey.isEmpty)
    assert(TitleForm("! (x)").unglossedKey.isEmpty)
    assert(TitleForm("Plain").unglossedKey.isEmpty)
  }

  test("withoutLeadingArticle leaves a lone article") {
    assert(withoutLeadingArticle(Seq("the", "film")) == Seq("film"))
    assert(withoutLeadingArticle(Seq("the")) == Seq("the"))
  }

  test("Qualifiers.of: a piece billed beside at least two works, more than the rest, and no work of its own") {
    val dark = MeasuredListing("Dark City: Director's Cut")
    def qualifiers(piece: Int, rest: Int, works: Set[Seq[String]] = Set(Seq("dark", "city"))) =
      Qualifiers(Map(("directorscut", true) -> piece, ("darkcity", false) -> rest), works)
    assert(qualifiers(2, 0).of(dark) == Set("directorscut"))
    val learned = qualifiers(2, 0)
    learned.of(dark); learned.of(dark)
    assert(learned.remembered == 1)   // once per distinct title read
    assert(qualifiers(1, 0).of(dark).isEmpty)
    assert(qualifiers(3, 3).of(dark).isEmpty)
    assert(qualifiers(3, 2).of(dark) == Set("directorscut"))
    assert(Qualifiers.Unknown.of(dark).isEmpty)
    assert(qualifiers(3, 0).of(MeasuredListing("Dark City: Director's Cut", originalTitle = Some("Director's Cut"))).isEmpty)
  }

  test("Qualifiers.of: learned from no piece billed beside another, it remembers no listing it was asked of") {
    // Qualifiers.Unknown relates every pair of listings over a worker's life: a memo there would hold every title.
    val none = Qualifiers(Map.empty)
    assert(none.of(MeasuredListing("Dark City: Director's Cut")).isEmpty)
    assert(none.remembered == 0)
  }

  test("Qualifiers.of: a leading piece some record is titled whole stays a work when the rest names no record's") {
    val dracula = MeasuredListing("Dracula (4K Restoration)")
    val billed  = Map(("dracula", false) -> 5, ("4krestoration", true) -> 0)
    assert(Qualifiers(billed, Set(Seq("dracula"))).of(dracula).isEmpty)
    assert(Qualifiers(billed, Set(Seq("dracula"), Seq("4k", "restoration"))).of(dracula) == Set("dracula"))
    assert(Qualifiers(billed, Set(Seq("dracula"), Seq("other"), Seq("4k", "restoration"))).of(dracula) == Set("dracula"))
    assert(Qualifiers(billed, Set.empty).of(dracula) == Set("dracula"))
  }

  test("Qualifiers.split cuts a title into its pieces and the rest, both ways round") {
    assert(Qualifiers.split("Dark City: Director's Cut", Seq("Director's Cut")).toSet ==
      Set((Seq("director", "s", "cut"), Seq("dark", "city"), true), (Seq("dark", "city"), Seq("director", "s", "cut"), false)))
  }

  test("Qualifiers.learn counts the distinct other pieces a record bills a piece beside") {
    val learned = Qualifiers.learn(Seq(Film("Dark City: Director's Cut"), Film("Alien: Director's Cut"), Film("Alien: Director's Cut")))
    assert(learned.companions.get(("directorscut", true)).contains(2))
    assert(learned.works.contains(Seq("alien", "director", "s", "cut")))
  }
}
