package services.titles

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TitleTextSpec extends AnyFlatSpec with Matchers {

  "decodeEntities" should "decode numeric entities in decimal and hex, and leave what is no code point" in {
    TitleText.decodeEntities("Caf&#233;") shouldBe "Café"
    TitleText.decodeEntities("Caf&#xE9;") shouldBe "Café"
    TitleText.decodeEntities("Caf&#xe9;") shouldBe "Café"
    TitleText.decodeEntities("&#65;&#x42;") shouldBe "AB"
    TitleText.decodeEntities("&#128512;") shouldBe "\uD83D\uDE00"
    TitleText.decodeEntities("a &#99999999999; b") shouldBe "a &#99999999999; b"
    TitleText.decodeEntities("a &#1114112; b") shouldBe "a &#1114112; b"
    TitleText.decodeEntities("a &#xZZ; b") shouldBe "a &#xZZ; b"
    TitleText.decodeEntities("a $1 &#36; b") shouldBe "a $1 $ b"
  }

  it should "decode every named entity, the ampersand last" in {
    TitleText.decodeEntities("&quot;&apos;&nbsp;&lt;&gt;") shouldBe "\"' <>"
    TitleText.decodeEntities("&laquo;&raquo;&ldquo;&rdquo;&bdquo;") shouldBe "«»\u201c\u201d\u201e"
    TitleText.decodeEntities("&hellip;&ndash;&mdash;") shouldBe "…–—"
    TitleText.decodeEntities("Tom &amp; Jerry") shouldBe "Tom & Jerry"
    TitleText.decodeEntities("&amp;quot;") shouldBe "&quot;"
    TitleText.decodeEntities("&amp;amp;") shouldBe "&amp;"
    TitleText.decodeEntities("&unknown; & more") shouldBe "&unknown; & more"
    TitleText.decodeEntities("plain") shouldBe "plain"
    TitleText.decodeEntities("") shouldBe ""
  }

  "spaceAfterSentenceMark" should "put back the space after a mark that two lower-case letters precede and a letter follows" in {
    TitleText.spaceAfterSentenceMark("Maastricht!\u201dRetransmisja") shouldBe "Maastricht!\u201d Retransmisja"
    TitleText.spaceAfterSentenceMark("rieu.niech") shouldBe "rieu. niech"
    TitleText.spaceAfterSentenceMark("ab?cd") shouldBe "ab? cd"
    TitleText.spaceAfterSentenceMark("ab!\u00bbcd") shouldBe "ab!\u00bb cd"
    TitleText.spaceAfterSentenceMark("ab.\"cd") shouldBe "ab.\" cd"
    TitleText.spaceAfterSentenceMark("ab.'cd") shouldBe "ab.' cd"
    TitleText.spaceAfterSentenceMark("a.b") shouldBe "a.b"
    TitleText.spaceAfterSentenceMark("S.W.A.T.") shouldBe "S.W.A.T."
    TitleText.spaceAfterSentenceMark("Vol.2") shouldBe "Vol.2"
    TitleText.spaceAfterSentenceMark("ab. cd") shouldBe "ab. cd"
    TitleText.spaceAfterSentenceMark("AB.cd") shouldBe "AB.cd"
    TitleText.spaceAfterSentenceMark("aB.cd") shouldBe "aB.cd"
    TitleText.spaceAfterSentenceMark("ab.1d") shouldBe "ab.1d"
    TitleText.spaceAfterSentenceMark("ab.") shouldBe "ab."
  }

  "frontArticle" should "put a capitalised, filed article back at the front" in {
    TitleText.frontArticle("Piano Tuner, The") shouldBe "The Piano Tuner"
    TitleText.frontArticle("Perfekte Urlaub, Der") shouldBe "Der Perfekte Urlaub"
    TitleText.frontArticle("Film, Les") shouldBe "Les Film"
    TitleText.frontArticle("Film,  Il") shouldBe "Il Film"
    TitleText.frontArticle("Powiedz mi, a") shouldBe "Powiedz mi, a"
    TitleText.frontArticle("Film, Xyz") shouldBe "Film, Xyz"
    TitleText.frontArticle("Film, Theee") shouldBe "Film, Theee"
    TitleText.frontArticle("Film, Gli") shouldBe "Gli Film"
    TitleText.frontArticle("Film") shouldBe "Film"
    TitleText.frontArticle(", The") shouldBe ", The"
  }

  "tidy" should "decode, space and front the article, in that order" in {
    TitleText.tidy("Piano Tuner, The") shouldBe "The Piano Tuner"
    TitleText.tidy("Maastricht!&quot;Retransmisja") shouldBe "Maastricht!\" Retransmisja"
  }

  "normalize" should "fold a multi-letter Roman numeral word to Arabic, in any case, and nothing else" in {
    TitleText.normalize("Mortal Kombat II") shouldBe "Mortal Kombat 2"
    TitleText.normalize("Mortal kombat ii") shouldBe "Mortal kombat 2"
    TitleText.normalize("Rocky V") shouldBe "Rocky V"
    TitleText.normalize("I Am Legend") shouldBe "I Am Legend"
    TitleText.normalize("Malcolm X") shouldBe "Malcolm X"
    TitleText.normalize("II-dubbing") shouldBe "II-dubbing"
    TitleText.normalize("a  II") shouldBe "a  2"
    TitleText.normalize("") shouldBe ""
    TitleText.normalize("II III IV VI VII VIII IX XI XII XIII XIV XV XVI XVII XVIII XIX XX") shouldBe
      "2 3 4 6 7 8 9 11 12 13 14 15 16 17 18 19 20"
    TitleText.normalize("Film XXI") shouldBe "Film XXI"
  }

  "caseSegment" should "sentence-case a segment all upper or all lower, leave one without letters" in {
    TitleText.caseSegment("1234") shouldBe "1234"
    TitleText.caseSegment("") shouldBe ""
    TitleText.caseSegment("ALL YOU NEED IS KILL") shouldBe "All you need is kill"
    TitleText.caseSegment("all you need is kill") shouldBe "All you need is kill"
    TitleText.caseSegment("A") shouldBe "A"
  }

  it should "down-case the shouted run of a mixed segment, leaving cased words byte-identical" in {
    TitleText.caseSegment("FEDERICO FELLINI: Ciao a tutti!") shouldBe "Federico Fellini: Ciao a tutti!"
    TitleText.caseSegment("GWIEZDNE WOJNY: Mandalorian i GROGU") shouldBe "Gwiezdne Wojny: Mandalorian i Grogu"
    TitleText.caseSegment("Liga Mistrzów UEFA") shouldBe "Liga Mistrzów UEFA"
    TitleText.caseSegment("NT Live Hamlet") shouldBe "NT Live Hamlet"
    TitleText.caseSegment("Rocky BALBOA II") shouldBe "Rocky Balboa II"
    TitleText.caseSegment("Rocky BALBOA II SPECIAL Edition") shouldBe "Rocky Balboa II Special Edition"
    TitleText.caseSegment("Malcolma XD CHEFS TABLE") shouldBe "Malcolma XD Chefs Table"
    TitleText.caseSegment("Film CC SUBS Here") shouldBe "Film CC Subs Here"
    TitleText.caseSegment("Captain America: CIVIL WAR heroes") shouldBe "Captain America: Civil War heroes"
    TitleText.caseSegment("Captain America: CIVIL heroes WAR") shouldBe "Captain America: CIVIL heroes WAR"
    TitleText.caseSegment("Film  FOO  BAR") shouldBe "Film  Foo  Bar"
    TitleText.caseSegment("Film FOO1 BAR2") shouldBe "Film Foo1 Bar2"
    TitleText.caseSegment("Film 123 BAR") shouldBe "Film 123 BAR"
    TitleText.caseSegment("Film FOO BAR baz") shouldBe "Film Foo Bar baz"
    TitleText.caseSegment("Film 12 FOO BAR") shouldBe "Film 12 Foo Bar"
    TitleText.caseSegment("Film XD L") shouldBe "Film XD L"
    TitleText.caseSegment("film XD, MI") shouldBe "film XD, Mi"
  }

  it should "keep Roman numerals up to 89 shouted, and words made of numeral letters down-cased" in {
    TitleText.caseSegment("Film MILD VIVID") shouldBe "Film Mild Vivid"
    TitleText.caseSegment("Film SHOUT III") shouldBe "Film Shout III"
    TitleText.caseSegment("Film SHOUT XXXIX") shouldBe "Film Shout XXXIX"
    TitleText.caseSegment("Film SHOUT LXXXIX") shouldBe "Film Shout LXXXIX"
    TitleText.caseSegment("Film SHOUT XC") shouldBe "Film Shout XC"
    TitleText.caseSegment("Film SHOUT XL") shouldBe "Film Shout XL"
    TitleText.caseSegment("Film SHOUT IX") shouldBe "Film Shout IX"
    TitleText.caseSegment("Film SHOUT IIII") shouldBe "Film Shout Iiii"
    TitleText.caseSegment("Film SHOUT (II)") shouldBe "Film Shout (II)"
  }

  "stripPunct" should "keep a-z and 0-9 of the deburred, lower-cased title" in {
    TitleText.stripPunct("Top Gun: Maverick") shouldBe "topgunmaverick"
    TitleText.stripPunct("Łódź 1990!") shouldBe "lodz1990"
    TitleText.stripPunct("Дом") shouldBe ""
    TitleText.stripPunct("") shouldBe ""
  }

  "strippedKey" should "fold the numerals first, and keep any alphanumeric character of any alphabet" in {
    TitleText.strippedKey("Mortal Kombat II") shouldBe "mortalkombat2"
    TitleText.strippedKey("Mortal kombat ii") shouldBe "mortalkombat2"
    TitleText.strippedKey("Łódź: 1990!") shouldBe "lodz1990"
    TitleText.strippedKey("Дом") shouldBe "дом"
    TitleText.strippedKey("") shouldBe ""
  }

  "displayLadderKey" should "rank richer punctuation, diacritics, mixed case, less junk, shorter, then the string" in {
    TitleText.displayLadderKey("Top Gun: Maverick") shouldBe ((-1, 0, -1, 0, 17, "Top Gun: Maverick"))
    TitleText.displayLadderKey("Top Gun Maverick") shouldBe ((0, 0, -1, 0, 16, "Top Gun Maverick"))
    TitleText.displayLadderKey("Diabeł") shouldBe ((0, -1, -1, 0, 6, "Diabeł"))
    TitleText.displayLadderKey("Diabel") shouldBe ((0, 0, -1, 0, 6, "Diabel"))
    TitleText.displayLadderKey("TOP GUN") shouldBe ((0, 0, 0, 0, 7, "TOP GUN"))
    TitleText.displayLadderKey("top gun") shouldBe ((0, 0, 0, 0, 7, "top gun"))
    TitleText.displayLadderKey("Werdykt.") shouldBe ((0, 0, -1, 1, 8, "Werdykt."))
    TitleText.displayLadderKey("„Arco”") shouldBe ((0, 0, -1, 2, 6, "„Arco”"))
    TitleText.displayLadderKey("A, b - c") shouldBe ((-2, 0, -1, 0, 8, "A, b - c"))
    TitleText.displayLadderKey("12 34") shouldBe ((0, 0, 0, 0, 5, "12 34"))
    TitleText.displayLadderKey("ź") shouldBe ((0, -1, 0, 0, 1, "ź"))
    TitleText.displayLadderKey("é") shouldBe ((0, -1, 0, 0, 1, "é"))
    TitleText.displayLadderKey("\u007f") shouldBe ((0, 0, 0, 1, 1, "\u007f"))
    TitleText.displayLadderKey("a\u007fb") shouldBe ((-1, 0, 0, 0, 3, "a\u007fb"))
    TitleText.displayLadderKey("") shouldBe ((0, 0, 0, 0, 0, ""))
  }

  "wellFormedTitle" should "refuse ALL-CAPS, double spaces and edge junk" in {
    TitleText.wellFormedTitle("Super Mario Galaxy Film") shouldBe true
    TitleText.wellFormedTitle("ALL YOU NEED IS KILL") shouldBe false
    TitleText.wellFormedTitle("Super Mario  Galaxy Film") shouldBe false
    TitleText.wellFormedTitle("Zaproszenie.") shouldBe false
    TitleText.wellFormedTitle(".Zaproszenie") shouldBe false
    TitleText.wellFormedTitle("„Arco”") shouldBe false
    TitleText.wellFormedTitle("2001") shouldBe true
    TitleText.wellFormedTitle("1984") shouldBe true
    TitleText.wellFormedTitle("A") shouldBe false
    TitleText.wellFormedTitle("") shouldBe false
    TitleText.wellFormedTitle("ABC 1") shouldBe false
    TitleText.wellFormedTitle("ABc") shouldBe true
  }
}
