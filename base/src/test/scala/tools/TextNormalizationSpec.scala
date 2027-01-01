package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The case that runs a Turkish-locale child JVM is in [[TextNormalizationIntegrationSpec]]. */
class TextNormalizationSpec extends AnyFlatSpec with Matchers {

  "the ASCII shortcut" should "take a string of characters below U+0080 only, and fold every other one" in {
    TextNormalization.isAscii("Heat 1995 ~\u007F") shouldBe true
    TextNormalization.isAscii("") shouldBe true
    TextNormalization.isAscii("abc\u0080") shouldBe false      // the first character past ASCII
    TextNormalization.isAscii("Amélie") shouldBe false
    TextNormalization.unlessAscii("Heat")(_ => fail("an ASCII string is never folded")) shouldBe "Heat"
    TextNormalization.unlessAscii("Amélie")(_.toUpperCase(java.util.Locale.ROOT)) shouldBe "AMÉLIE"
    TextNormalization.deburr("Amélie Łódź") shouldBe "Amelie lodz"
  }

  "alphanumericFold" should "fold case, diacritics and punctuation away, and drop what deburr leaves outside ASCII" in {
    // ł and the ASCII fold's shape are TitleKeyPropertySpec's; this is the alphabet decision
    TextNormalization.alphanumericFold("Top Gun: Maverick") shouldBe "topgunmaverick"
    TextNormalization.alphanumericFold("Ваяна 2") shouldBe "2"
  }

  "romanizeCyrillic" should "transliterate a Ukrainian-dubbed title to its Latin search form" in {
    // The live bug: "Ваяна" (Vaiana, Ukrainian dub) must romanize to "Vaiana" so
    // it shares a search title / TMDB query with the Latin listing.
    TextNormalization.romanizeCyrillic("Ваяна") shouldBe "Vaiana"
    TextNormalization.romanizeCyrillic("ваяна") shouldBe "vaiana"
  }

  it should "leave pure-Latin strings byte-identical" in {
    TextNormalization.romanizeCyrillic("Vaiana") shouldBe "Vaiana"
    TextNormalization.romanizeCyrillic("Top Gun: Maverick") shouldBe "Top Gun: Maverick"
  }

  it should "transliterate multi-char letters and drop soft/hard signs" in {
    TextNormalization.romanizeCyrillic("Щастя") shouldBe "Shchastia"   // щ→shch, я→ia
    TextNormalization.romanizeCyrillic("Хижак") shouldBe "Khyzhak"      // х→kh, и→y, ж→zh
    TextNormalization.romanizeCyrillic("день") shouldBe "den"           // ь dropped
  }

  "titleCaseIfAllLower" should "title-case an all-lowercase label and leave any other alone" in {
    TextNormalization.titleCaseIfAllLower("science fiction") shouldBe "Science Fiction"
    TextNormalization.titleCaseIfAllLower("Sci-Fi") shouldBe "Sci-Fi"
    TextNormalization.titleCaseIfAllLower("film noir w iMax") shouldBe "film noir w iMax"
    TextNormalization.titleCaseIfAllLower("dramat, sci-fi") shouldBe "Dramat, Sci-Fi"
    TextNormalization.titleCaseIfAllLower("") shouldBe ""
  }

  "titleCaseIfAllCaps" should "leave properly-cased strings alone" in {
    TextNormalization.titleCaseIfAllCaps("Karl Urban")  shouldBe "Karl Urban"
    TextNormalization.titleCaseIfAllCaps("Anne Hathaway, Meryl Streep") shouldBe "Anne Hathaway, Meryl Streep"
  }

  it should "leave mixed-case strings alone even if mostly uppercase" in {
    // A single lowercase letter is enough signal that the source already
    // cased the string and we shouldn't second-guess.
    TextNormalization.titleCaseIfAllCaps("MARTYN Ford") shouldBe "MARTYN Ford"
  }

  it should "title-case an ALL CAPS comma-list of names" in {
    TextNormalization.titleCaseIfAllCaps("KARL URBAN, ADELINE RUDOLPH, LEWIS TAN") shouldBe
      "Karl Urban, Adeline Rudolph, Lewis Tan"
  }

  it should "preserve dotted initials when title-casing" in {
    // "C.J." reads as the start of a fresh word after each dot, so each
    // initial letter stays uppercase.
    TextNormalization.titleCaseIfAllCaps("C.J. BLOOMFIELD")  shouldBe "C.J. Bloomfield"
    TextNormalization.titleCaseIfAllCaps("F.B.I. AGENT")     shouldBe "F.B.I. Agent"
  }

  it should "handle apostrophes and hyphens" in {
    TextNormalization.titleCaseIfAllCaps("O'BRIEN")    shouldBe "O'Brien"
    TextNormalization.titleCaseIfAllCaps("MARY-ANN")   shouldBe "Mary-Ann"
  }

  it should "return empty input unchanged" in {
    TextNormalization.titleCaseIfAllCaps("") shouldBe ""
  }

  it should "start a word after any non-letter, digits included, and case letters beyond ASCII" in {
    TextNormalization.titleCaseIfAllCaps("ŁÓDŹ 2KINO R2D2") shouldBe "Łódź 2Kino R2D2"
    TextNormalization.titleCaseIfAllCaps("  ÆON  FLUX ") shouldBe "  Æon  Flux "
    TextNormalization.titleCaseIfAllCaps("1984 / 2049") shouldBe "1984 / 2049"
  }

  // ── sentenceCase ─────────────────────────────────────────────────────────────

  "sentenceCase" should "capitalise after a 4+ letter word or a digit, never after a short abbreviation" in {
    TextNormalization.sentenceCase("MAVKA. PRAWDZIWY MIT") shouldBe "Mavka. Prawdziwy mit"
    TextNormalization.sentenceCase("KINO. ALE") shouldBe "Kino. Ale"
    TextNormalization.sentenceCase("SKARPETEK 3. ALE KOSMOS") shouldBe "Skarpetek 3. Ale kosmos"
    TextNormalization.sentenceCase("FILM ANG. NAPISAMI") shouldBe "Film ang. napisami"
  }

  it should "not capitalise after a dot ending no word, nor read before the string's start" in {
    TextNormalization.sentenceCase(". abc") shouldBe ". abc"
    TextNormalization.sentenceCase("(1). abc") shouldBe "(1). abc"
    TextNormalization.sentenceCase("KINO. ") shouldBe "Kino. "
    TextNormalization.sentenceCase("") shouldBe ""
  }

  // ── dropTrailingPartialNameIfLong ──────────────────────────────────────────

  "dropTrailingPartialNameIfLong" should "leave short strings alone" in {
    TextNormalization.dropTrailingPartialNameIfLong("Karl Urban, Meryl Streep") shouldBe
      "Karl Urban, Meryl Streep"
  }

  it should "strip the trailing partial name when the cast string is at Cinema City's truncation length" in {
    // Exact production case: Cinema City's filmDetails JSON caps at ~232
    // chars and `C.J. BLOOMFI` is "C.J. Bloomfield" cut mid-word.
    val truncated = "KARL URBAN, ADELINE RUDOLPH, LEWIS TAN, JESSICA MCNAMEE, JOSH LAWSON, " +
      "TADANOBU ASANO, MEHCAD BROOKS, LUDI LIN, DAMON HERRIMAN, TATI GABRIELLE, MARTYN FORD, " +
      "CHIN HAN, JOE TASLIM, HIROYUKI SANADA, DESMOND CHIAM, ANA THU NGUYEN, MAX HUANG, C.J. BLOOMFI"
    TextNormalization.dropTrailingPartialNameIfLong(truncated) should endWith ("MAX HUANG")
    TextNormalization.dropTrailingPartialNameIfLong(truncated) should not include "BLOOMFI"
  }

  it should "cut from the threshold's length on, not only past it" in {
    val atThreshold = "a" * 228 + ",b"
    TextNormalization.dropTrailingPartialNameIfLong(atThreshold) shouldBe "a" * 228
  }

  it should "leave the input alone when there's no comma to cut on (single-name suspected truncation)" in {
    // 240 chars of one word — no comma to fall back on; preserve and move on.
    val noComma = "A" * 240
    TextNormalization.dropTrailingPartialNameIfLong(noComma) shouldBe noComma
  }

  // ── stripHtml ─────────────────────────────────────────────────────────────

  "stripHtml" should "strip div and br wrappers from a Multikino synopsis" in {
    val raw = "<div>Młodzi ludzie są świadkami wypadku.</div><div><br></div>"
    TextNormalization.stripHtml(raw) shouldBe "Młodzi ludzie są świadkami wypadku."
  }

  it should "return plain text unchanged" in {
    TextNormalization.stripHtml("No tags here.") shouldBe "No tags here."
  }

  it should "collapse whitespace left by removed tags" in {
    TextNormalization.stripHtml("<p>First paragraph.</p>  <p>Second.</p>") shouldBe "First paragraph. Second."
  }

  it should "decode HTML entities" in {
    TextNormalization.stripHtml("caf&eacute; &amp; bar") shouldBe "café & bar"
  }

  // ── stripHtmlKeepingParagraphs ────────────────────────────────────────────

  "stripHtmlKeepingParagraphs" should "keep each <p> block as its own paragraph" in {
    TextNormalization.stripHtmlKeepingParagraphs(
      """<p class="bo-p">First paragraph.</p><p class="bo-p">Second.</p>""") shouldBe
      "First paragraph.\n\nSecond."
  }

  it should "collapse whitespace inside a paragraph and decode entities" in {
    TextNormalization.stripHtmlKeepingParagraphs("<p>caf&eacute;   &amp;\n bar</p>") shouldBe "café & bar"
  }

  it should "drop empty paragraphs rather than emit blank-line runs" in {
    TextNormalization.stripHtmlKeepingParagraphs("<p>One.</p><p>  </p><p>Two.</p>") shouldBe "One.\n\nTwo."
  }

  it should "fall back to a flat strip when there are no <p> blocks" in {
    TextNormalization.stripHtmlKeepingParagraphs("Plain <b>text</b><br>here.") shouldBe "Plain text here."
  }

  // ── stripUrls ─────────────────────────────────────────────────────────────

  "stripUrls" should "keep one blank line between paragraphs however many there were" in {
    TextNormalization.stripUrls("Akapit.\n\n\n\nDrugi.") shouldBe "Akapit.\n\nDrugi."
  }

  it should "drop a leading YouTube watch URL folded into a synopsis" in {
    // Exact production shape (confirmed in prod Mongo): KINOkawiarnia Stacja
    // Falenica's detail page has the distributor's "watch on YouTube" link
    // pasted into the synopsis block (`div.section.tresc`), so `FalenicaClient`'s
    // `.text` read prepends the bare URL to the blurb. This was the longest
    // synopsis across 19 cinemas, so longest-wins surfaced it on every city's
    // film page (Orły Republiki). `embeds_referring_euri` points at the
    // distributor site the editor copied the link from.
    val raw = "https://www.youtube.com/watch?v=ERysio3sHjw&source_ve_path=MjM4NTE&embeds_referring_euri=" +
      "https%3A%2F%2Faurorafilms.pl%2F Nowy film laureata Złotej Palmy George Fahmy to największa produkcja."
    TextNormalization.stripUrls(raw) shouldBe
      "Nowy film laureata Złotej Palmy George Fahmy to największa produkcja."
  }

  it should "drop a URL embedded mid-text and close the gap" in {
    TextNormalization.stripUrls("Zwiastun: https://youtu.be/abc123 — świetny film.") shouldBe
      "Zwiastun: — świetny film."
  }

  it should "drop a bare www. URL" in {
    TextNormalization.stripUrls("Więcej na www.kinomuza.pl/orly już dziś.") shouldBe
      "Więcej na już dziś."
  }

  it should "leave URL-free text unchanged" in {
    TextNormalization.stripUrls("Nowy film laureata Złotej Palmy.") shouldBe
      "Nowy film laureata Złotej Palmy."
  }

  it should "preserve paragraph breaks (\\n\\n) that the mobile apps render" in {
    // Kino Muza joins `<p>` blocks with "\n\n"; iOS/Android render those as
    // paragraph separators via /api/details, so the cleaner must not flatten
    // them — only horizontal gaps left by a removed URL get collapsed.
    val raw = "Pierwszy akapit. https://youtu.be/x\n\nDrugi akapit."
    TextNormalization.stripUrls(raw) shouldBe "Pierwszy akapit.\n\nDrugi akapit."
  }

  it should "return empty when the text is nothing but a URL" in {
    TextNormalization.stripUrls("https://www.youtube.com/watch?v=ERysio3sHjw") shouldBe ""
  }

  // ── sentenceCase ────────────────────────────────────────────────────────────

  "sentenceCase" should "lowercase the rest and keep sentence-ending capitals" in {
    TextNormalization.sentenceCase("MAVKA. PRAWDZIWY MIT") shouldBe "Mavka. Prawdziwy mit"
  }

  // The regex the letters-and-digits scan replaced, kept as its oracle: Java's \p{L} is the five
  // letter categories and \p{N} the three number ones, read per code point.
  private val NonLetterOrDigitRegex = java.util.regex.Pattern.compile("[^\\p{L}\\p{N}]+")
  private val awkward = Seq("", " ", "--", "Top Gun: Maverick", "  leading and trailing  ", "Spider-Man 2 (2004)",
    "Pan Tadeusz, czyli ostatni zajazd na Litwie", "Ваяна 2", "千と千尋の神隠し", "E=mc²", "Ⅻ Rocky Ⅳ", "İstanbul",
    "Cafe\u0301 Society", "𝔘𝔫𝔦𝔠𝔬𝔡𝔢 𝟙𝟚𝟛", "a\ud83c\udfacb", "tab\tnew\nline", "½ price", "L'Été", "\ud800 lone surrogate")
  private val random = new scala.util.Random(20260930)
  private val sweep = Seq.fill(2000)(new String(Array.fill(random.nextInt(12))(random.nextInt(0x2FFFF) match {
    case cp if cp >= 0xD800 && cp <= 0xDFFF => 'x'.toInt
    case cp                                 => cp
  }).flatMap(Character.toChars)))

  "lettersAndDigitsRuns" should "split exactly where the letters-and-digits regex did, dropping empty runs" in {
    (awkward ++ sweep).foreach { s =>
      withClue(s.codePoints.toArray.map(Integer.toHexString).mkString(" ")) {
        TextNormalization.lettersAndDigitsRuns(s) shouldBe NonLetterOrDigitRegex.split(s).filter(_.nonEmpty).toSeq
      }
    }
  }

  "lettersAndDigitsOnly" should "keep exactly what the letters-and-digits regex kept" in {
    (awkward ++ sweep).foreach { s =>
      withClue(s.codePoints.toArray.map(Integer.toHexString).mkString(" ")) {
        TextNormalization.lettersAndDigitsOnly(s) shouldBe NonLetterOrDigitRegex.matcher(s).replaceAll("")
      }
    }
  }

  "CyrillicShared" should "hold the 30 letters both schemes spell alike, and none of the seven they spell apart" in {
    TextNormalization.CyrillicShared should have size 30
    TextNormalization.CyrillicShared.keySet.intersect("гєёїйюя".toSet) shouldBe empty
    "щука".map(TextNormalization.CyrillicShared).mkString shouldBe "shchuka"
  }

  "the pass-through folds" should "return the very same string when there is nothing to fold" in {
    val plain = new String("Top Gun 2")
    TextNormalization.deburr(plain) should be theSameInstanceAs plain
    TextNormalization.lettersAndDigitsOnly(new String("abc123")) shouldBe "abc123"
    val letters = new String("abc123")
    TextNormalization.lettersAndDigitsOnly(letters) should be theSameInstanceAs letters
    val latin = new String("Vaiana")
    TextNormalization.romanizeCyrillic(latin) should be theSameInstanceAs latin
    TextNormalization.lettersAndDigitsOnly("a-b") shouldBe "ab"
  }

  "deburr" should "fold from the first non-ASCII character, DEL still ASCII" in {
    TextNormalization.deburr("abc\u007f") shouldBe "abc\u007f"
    TextNormalization.deburr("abcé") shouldBe "abce"
    TextNormalization.deburr("é") shouldBe "e"
  }

  "romanizeCyrillic" should "romanize a title that mixes Cyrillic with other characters" in {
    TextNormalization.romanizeCyrillic("Ваяна 2") shouldBe "Vaiana 2"
    TextNormalization.romanizeCyrillic("2 Ваяна") shouldBe "2 Vaiana"
  }

  "titleCaseIfAllCaps" should "leave digits and punctuation as they are" in {
    TextNormalization.titleCaseIfAllCaps("TOP GUN 2: MAVERICK") shouldBe "Top Gun 2: Maverick"
  }

  "stripUrls" should "leave a gap where an address sat inside a word's neighbours" in {
    TextNormalization.stripUrls("see,http://x.test/a tail") shouldBe "see, tail"
    TextNormalization.stripUrls("a(www.x.test)b") shouldBe "a("
  }
}
