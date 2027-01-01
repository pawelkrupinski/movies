package tools

import tools.LibraryEquality.given

import java.text.Normalizer
import java.util.Locale
import java.util.regex.Pattern

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup

/**
 * Shared text-normalization primitives. CLAUDE.md threshold-2 extraction:
 * the same NFD-decompose + strip-diacritics + Polish-`ł`-fold chain was
 * duplicated in `TitleNormalizer`, `MetacriticClient`, `RottenTomatoesClient`,
 * `FilmwebClient`, and a few others. Centralised here so future edits to
 * the rule (e.g. additional digraph folds) propagate everywhere at once.
 *
 * The regex constants are precompiled `Pattern`s rather than inline
 * `String.replaceAll` literals: `deburr` sits on the hottest path in the
 * worker (every `TitleNormalizer.sanitize`, called per movie × per cinema
 * × per tick, plus every rating client's title fold), and `String.replaceAll`
 * recompiles its `Pattern` on every call. Compile once, reuse forever.
 */
object TextNormalization {

  private val CombiningMarks   = Pattern.compile("\\p{M}")
  private val Whitespace       = Pattern.compile("\\s+")
  private val UrlToken         = Pattern.compile("(?i)(?:https?://|www\\.)\\S+")
  private val HorizontalGaps   = Pattern.compile("[ \\t\\x0B\\f\\r]+")
  private val SpacedNewline    = Pattern.compile(" ?\\n ?")
  private val BlankLineRuns    = Pattern.compile("\\n{3,}")
  private val NotAsciiAlphanumeric = Pattern.compile("[^a-z0-9]+")

  /** A letter or a number, as `\p{L}` and `\p{N}` read a code point: the five letter categories
   *  and the three number ones. */
  private def letterOrNumber(codePoint: Int): Boolean = (Character.getType(codePoint): @scala.annotation.switch) match {
    case Character.UPPERCASE_LETTER | Character.LOWERCASE_LETTER | Character.TITLECASE_LETTER | Character.MODIFIER_LETTER |
         Character.OTHER_LETTER | Character.DECIMAL_DIGIT_NUMBER | Character.LETTER_NUMBER | Character.OTHER_NUMBER => true
    case _ => false
  }

  /** `s`'s runs of letters and digits, in order — every title tokenizer's words. A scan, not
   *  `[^\p{L}\p{N}]+`: the identity model splits every title of every record it reads, and the
   *  regex was a third of its CPU. */
  def lettersAndDigitsRuns(s: String): Seq[String] = {
    val runs  = Seq.newBuilder[String]
    var start = -1
    var i     = 0
    while i < s.length do {
      val codePoint = s.codePointAt(i)
      if letterOrNumber(codePoint) then { if start < 0 then start = i }
      else if start >= 0 then { runs += s.substring(start, i); start = -1 }
      i += Character.charCount(codePoint)
    }
    if start >= 0 then runs += s.substring(start)
    runs.result()
  }

  /** `s` with everything but its letters and digits dropped. */
  def lettersAndDigitsOnly(s: String): String = {
    val kept = new java.lang.StringBuilder(s.length)
    var i    = 0
    while i < s.length do {
      val codePoint = s.codePointAt(i)
      if letterOrNumber(codePoint) then { kept.appendCodePoint(codePoint): Unit }
      i += Character.charCount(codePoint)
    }
    if kept.length == s.length then s else kept.toString
  }

  /**
   * NFD-decompose `s`, drop combining marks, then fold Polish `ł`/`Ł` → `l`
   * (NFD doesn't decompose `ł` so a separate replace is required). Case is
   * preserved — callers that want lowercase append `.toLowerCase` themselves
   * so this helper is reusable in display-side paths too.
   *
   * FROZEN. `TitleRuleKey` derives stored title-rule keys from this fold, so a
   * new letter mapping here silently re-keys every rule in prod — adding `ß` →
   * `ss` turned `kino-wei-haus` into `kino-weisshaus`. A caller needing a wider
   * fold does it locally (see `CinemaCorroboration.nameTokens`).
   */
  private[tools] def isAscii(s: String): Boolean = s.forall(_ < '\u0080')

  def deburr(s: String): String = unlessAscii(s)(decomposed)

  /** `s` itself when it is ASCII, else `fold(s)`: ASCII has nothing to decompose, no combining mark and no `ł`, so most
   *  titles skip the normalizer. `fold` is a parameter so a spec can see that the skip happens (the folded result of
   *  an ASCII string is the same text, which no output check tells apart).
   *  Read char by char: `chars().allMatch` built a stream, its spliterator and sink per call, and the resolver folds
   *  titles per compared pair (worker-pl's identity model, JFR 2026-10-05). */
  private[tools] def unlessAscii(s: String)(fold: String => String): String = if isAscii(s) then s else fold(s)

  private def decomposed(s: String): String =
    CombiningMarks.matcher(Normalizer.normalize(s, Normalizer.Form.NFD)).replaceAll("")
      .replace('ł', 'l').replace('Ł', 'l')

  /** `s` [[deburr]]ed, lower-cased and kept to its ASCII letters and digits — the shape a title-only resolver's
   *  corroboration compares a query with a candidate's name in ("Vaiana " and "vaiana", "Amélie" and "AMELIE" alike).
   *  Anything outside ASCII that `deburr` does not fold (Cyrillic, CJK) is dropped. */
  def alphanumericFold(s: String): String =
    NotAsciiAlphanumeric.matcher(deburr(s).toLowerCase(Locale.ROOT)).replaceAll("")

  // Cyrillic → Latin transliteration for the EXTERNAL-SEARCH title tier only
  // (`TitleNormalizer.apiQuery`). Ukrainian-dubbed releases list under their
  // Cyrillic title ("Ваяна"): TMDB's title search doesn't resolve the Cyrillic
  // string, and `sanitize` keeps it in its own (Cyrillic) key — so the row never
  // gets a tmdbId and never folds onto the Latin "Vaiana" record. Romanizing the
  // SEARCH title (never the stored/display title, never the merge key's own
  // input) lets BOTH the TMDB lookup AND the since-deleted `FilmCanonicalizer`'s
  // `sanitize(apiQuery)` search-title union edge treated "Ваяна" and "Vaiana" as
  // one film.
  //
  // The table leans Ukrainian-national (я→ia so "Ваяна"→"Vaiana"; і→i, и→y,
  // х→kh, г→h …) since Ukrainian dubs are the Cyrillic titles we actually see in
  // Polish listings; the common Russian-only letters are covered too. The scheme
  // is deliberately lossy, and that is SAFE here: the canonicalizer union edge is
  // EXACT-match gated, so an imperfect transliteration can only fail to merge two
  // rows — it can never merge two genuinely different films.
  /** The Cyrillic letters every transliteration scheme of the repository spells alike: this search romanization and the
   *  identity measures' title-key one each add their own spelling of the rest (г, є, ё, ї, й, ю, я), so the two cannot
   *  drift apart where they agree. */
  val CyrillicShared: Map[Char, String] = Map(
    'а' -> "a", 'б' -> "b", 'в' -> "v", 'ґ' -> "g", 'д' -> "d", 'е' -> "e", 'ж' -> "zh", 'з' -> "z", 'и' -> "y", 'і' -> "i",
    'к' -> "k", 'л' -> "l", 'м' -> "m", 'н' -> "n", 'о' -> "o", 'п' -> "p", 'р' -> "r", 'с' -> "s", 'т' -> "t", 'у' -> "u",
    'ф' -> "f", 'х' -> "kh", 'ц' -> "ts", 'ч' -> "ch", 'ш' -> "sh", 'щ' -> "shch", 'ъ' -> "", 'ы' -> "y", 'ь' -> "", 'э' -> "e")

  private val CyrillicToLatin: Map[Char, String] = CyrillicShared ++ Map(
    'г' -> "h", 'є' -> "ie", 'ї' -> "i", 'й' -> "i", 'ю' -> "iu", 'я' -> "ia",
    // Russian-only letter that also surfaces in imported titles.
    'ё' -> "e"
  )

  /** Transliterate Cyrillic letters in `s` to Latin, leaving every other
   *  character (Latin, digits, punctuation) byte-identical. Pure-Latin strings
   *  are returned unchanged via the leading fast-path, so the entire existing
   *  Latin corpus is untouched. Case of the first Latin char follows the source
   *  letter's case (so "Ваяна" → "Vaiana", "ваяна" → "vaiana"); downstream
   *  callers lowercase for search/keys anyway. See `CyrillicToLatin`. */
  def romanizeCyrillic(s: String): String = {
    if !s.exists(isCyrillic) then s
    else {
      val sb = new StringBuilder(s.length + 4)
      s.foreach { ch =>
        CyrillicToLatin.get(ch.toLower) match {
          case Some(latin) if ch.isUpper && latin.nonEmpty =>
            sb.append(latin.take(1).map(_.toUpper)).append(latin.drop(1))
          case Some(latin) => sb.append(latin)
          case None        => sb.append(ch)
        }
      }
      sb.toString
    }
  }

  private def isCyrillic(c: Char): Boolean =
    Character.UnicodeScript.of(c.toInt) == Character.UnicodeScript.CYRILLIC

  /**
   * Convert an ALL-CAPS string to Title Case (each word's first letter
   * uppercase, rest lowercase). Returns the input unchanged when any
   * lowercase letter is present — that signals the source already sent
   * proper casing and we shouldn't second-guess.
   *
   * Word boundary is "any non-letter starts a fresh word", so dotted
   * abbreviations (`C.J.`), apostrophes (`O'BRIEN` → `O'Brien`), and
   * hyphenated names (`MARY-ANN` → `Mary-Ann`) all do the right thing
   * without special-casing. Falls short on Gaelic / Mc-/Mac- (`MCNAMEE`
   * → `Mcnamee` not `McNamee`); acceptable trade-off vs. a custom rule
   * table for one prefix family.
   */
  def titleCaseIfAllCaps(s: String): String =
    if s.exists(c => c.isLetter && c.isLower) then s
    else s.indices.map { i =>
      val character = s.charAt(i)
      if i > 0 && s.charAt(i - 1).isLetter then character.toLower
      else character.toUpper
    }.mkString

  /** Title-case each whitespace-separated word — "science fiction" →
   *  "Science Fiction". Leaves already-mixed-case strings alone (so
   *  "Sci-Fi" stays "Sci-Fi"). Used to normalise Helios' all-lowercase
   *  genre labels at the write boundary. */
  def titleCaseIfAllLower(s: String): String = {
    if s.isEmpty || s.exists(c => c.isLetter && c.isUpper) then s
    else titleCaseIfAllCaps(s.toUpperCase(Locale.ROOT))
  }

  /** Sentence-case `s`: lowercase everything, capitalise the first letter, and
   *  capitalise the letter after a ". " only when the preceding token looks like
   *  a sentence end — a digit, or a 4+ letter word. So "MAVKA. PRAWDZIWY MIT" →
   *  "Mavka. Prawdziwy mit" and "SKARPETEK 3. ALE KOSMOS" capitalises after the
   *  "3.", while Polish 2–3 letter abbreviations ("ANG. NAPISAMI", "REŻ. JANA")
   *  stay lower. Unconditional — callers gate on all-caps/all-lower themselves
   *  (see `TitleNormalizer.recase`). Shared by the central scraper casing stage
   *  (was duplicated in RialtoClient / MultikinoParser / ScraperParse). */
  def sentenceCase(s: String): String = {
    if s.isEmpty then s
    else {
      val chars = s.toLowerCase(Locale.ROOT).toCharArray
      chars(0) = chars(0).toUpper
      var i = 0
      while i + 2 < chars.length do {
        if chars(i) == '.' && chars(i + 1) == ' ' && precedingTokenEndsSentence(chars, i) then
          chars(i + 2) = chars(i + 2).toUpper
        i += 1
      }
      new String(chars)
    }
  }

  /** True if the character run ending at `dotIdx - 1` looks like a sentence-
   *  ending token: a digit (sequel/chapter number) or a 4+ letter word. */
  private def precedingTokenEndsSentence(chars: Array[Char], dotIdx: Int): Boolean = {
    dotIdx != 0 && {
      val prev = chars(dotIdx - 1)
      prev.isDigit || (prev.isLetter && {
        var letters = 0
        var j = dotIdx - 1
        while j >= 0 && chars(j).isLetter do { letters += 1; j -= 1 }
        letters >= 4
      })
    }
  }

  /** Flatten markup to a single line of prose — every whitespace run, including
   *  the paragraph breaks the tags encoded, collapses to one space. */
  def stripHtml(s: String): String =
    Whitespace.matcher(Jsoup.parse(s).text()).replaceAll(" ").trim

  /**
   * Flatten markup to prose while KEEPING paragraph boundaries as `\n\n`.
   *
   * For synopses delivered as HTML in a JSON field — Webedia's `synopsisFull`
   * ships `<p class="bo-p">…</p><p class="bo-p">…</p>` — `stripHtml` would run
   * the plot and the "new film by …" note together into one wall of text. Each
   * block-level `<p>` becomes its own paragraph instead, matching the blank-line
   * convention the detail view (`white-space:pre-wrap`) and `/api/details`
   * already render.
   *
   * Falls back to `stripHtml` when the input has no `<p>` blocks, so a
   * plain-text or `<br>`-joined value is still cleaned rather than emptied.
   */
  def stripHtmlKeepingParagraphs(s: String): String = {
    val paragraphs = Jsoup.parse(s).select("p").asScala
      .map(p => Whitespace.matcher(p.text()).replaceAll(" ").trim)
      .filter(_.nonEmpty)
    if paragraphs.isEmpty then stripHtml(s) else paragraphs.mkString("\n\n")
  }

  /**
   * Strip URL tokens out of free text. Cinema detail pages occasionally
   * inline a "watch the trailer" link inside the synopsis paragraph, so
   * Jsoup's `.text()` folds the bare URL into the blurb — e.g. Kino Muza's
   * "Orły Republiki" page yields
   * `"https://www.youtube.com/watch?v=… Nowy film laureata…"`. A raw URL
   * reads badly AND, being one unbreakable token, overflows the flex column
   * on the film-detail page and shoves the synopsis below the poster.
   *
   * Removes every `http(s)://…` / `www.…` run up to the next whitespace, then
   * tidies only the *horizontal* gap left behind. Paragraph breaks (`\n\n`,
   * which Kino Muza uses to join `<p>` blocks and the iOS/Android apps render
   * via `/api/details`) are deliberately preserved.
   */
  def stripUrls(s: String): String = {
    val noUrls   = UrlToken.matcher(s).replaceAll("")
    val oneLine  = HorizontalGaps.matcher(noUrls).replaceAll(" ")   // collapse horizontal runs, keep '\n'
    val tightNl  = SpacedNewline.matcher(oneLine).replaceAll("\n")  // drop spaces hugging a newline
    BlankLineRuns.matcher(tightNl).replaceAll("\n\n").trim          // cap blank-line runs at one
  }

  def dropTrailingPartialNameIfLong(s: String, threshold: Int = 230): String =
    if s.length < threshold then s
    else s.lastIndexOf(',') match {
      case -1  => s
      case index => s.substring(0, index).trim
    }
}
