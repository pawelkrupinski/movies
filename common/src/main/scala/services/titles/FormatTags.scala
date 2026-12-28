package services.titles

import java.util.Locale

import tools.Whitespace.collapsedSpaces

/**
 * The single source of truth for peeling a screen-format / language tag off a
 * film title — `(Napisy PL)`, `[2D DUBBING]`, `- 2D dubbing`, `/napisy`,
 * `…_3D`, a bare trailing `NAPISY 2D` — into display tokens ([[FormatToken]]'s values:
 * 2D / 3D / IMAX / 4DX / ATMOS / DUB / NAP / LEK / SUB, prints and language versions among them) while rewriting the title to its clean base (the format
 * words AND their adjacent brackets / slashes / dashes removed). With them, stacked in any order, the showing's
 * notes that carry no badge: a box office's certificate and running time, a note between asterisks, a German
 * re-release mark.
 *
 * Lives in `common` so BOTH the ingest choke point
 * (`MovieCache.recordCinemaScrape`, which every scrape path shares) and the
 * worker cinema clients (which call it directly) use one
 * implementation, instead of format handling being scattered across per-client
 * code and the title-rule set.
 *
 * ONE carve-out: a Ukrainian-language screening ("… ukraiński dubbing") is a
 * distinct audience that stays its own card, so a `dub`/`lektor` word is NOT
 * stripped when it directly follows `ukraiński`/`ukrainian` — the title is kept
 * whole. Only dub/lektor are guarded; `napisy`/`2D`/etc. still strip.
 */
object FormatTags {

  /** Lower-case format/version word → the display token it maps to. The token
   *  vocabulary is fixed across the app so all sources agree. Words droppable
   *  from a title but with no version meaning (premiera, dolby, …) are NOT here;
   *  they're stripped without yielding a token. ("dolby" is the bare carrier for
   *  "Dolby Atmos" — it yields no token of its own; the "atmos" word carries the
   *  ATMOS badge, so "Dolby Atmos" and a bare "Atmos" both surface one ATMOS.) */
  val FormatToken: Map[String, String] = Map(
    "napisy" -> "NAP", "nap" -> "NAP", "dubbing" -> "DUB", "dub" -> "DUB", "dubb" -> "DUB",
    "lektor" -> "LEK", "lek" -> "LEK", "2d" -> "2D", "3d" -> "3D", "imax" -> "IMAX", "4dx" -> "4DX",
    "atmos" -> "ATMOS",
    // English-language venues' version words, and the print/projection a repertory screening names
    // ("Spirited Away (Dubbed)", "Collateral (35mm)"); SUB/DUB take the country's own spelling in
    // `ScreeningTokens` ("2d sub" in Poland is NAP).
    "sub" -> "SUB", "subs" -> "SUB", "subtitled" -> "SUB", "subtitles" -> "SUB", "dubbed" -> "DUB",
    "35mm" -> "35MM", "70mm" -> "70MM", "4k" -> "4K",
    // Germany's language versions, which its venues write into the title as often as into a field.
    "ov" -> "OV", "omu" -> "OmU", "omeu" -> "OmeU", "df" -> "DF", "originalversion" -> "OV"
  )

  // FORMAT/version words only — screen format (2D/3D/IMAX/4DX/Dolby/Atmos) and
  // language version (dub/napisy/lektor). Deliberately NOT screening-type words
  // (premiera, pokaz, seans, specjalny, przedpremierowy, …): a premiere / special /
  // pre-premiere / senior-club screening is a distinct EVENT that stays its own
  // card (like a programme prefix or "+ event"), so those words are never stripped
  // — and keeping them out also avoids partial-stripping a multi-word event label
  // ("UROCZYSTA POLSKA PREMIERA" would otherwise lose only its last word).
  // Every word of a badge ([[FormatToken]]), and the two that carry none: "dolby", "Dolby Atmos"'s carrier, and "engl",
  // a version's language ("engl. OV").
  private val FormatVersionWords = FormatToken.keySet ++ Set("dolby", "engl")
  /** One of [[FormatVersionWords]] as a whole word (longest first), for the glued-tag look-aheads below. */
  private val FormatVersionWord = "(?:" + FormatVersionWords.toSeq.sortBy(-_.length).mkString("|") + """)\b"""
  private val FormatSeparators = Set("-", "–", "—", "|", "/", ":")
  // "… - ON 35MM", "… in 70mm", Kino Kolory's "REQUIEM DLA SNU w 4K", "Carmen in 3D", "… The Tour Live In 3D": a
  // print or a screen is billed with a preposition, which goes with it (left behind, the title ended "REQUIEM DLA
  // SNU w", "… The Tour Live In").
  // ... and the invitation a box office words it as ("Arrietty (4K Restoration) Experience It In IMAX", Cineworld)
  private val FormatPreposition = """(?i)\s+(?:experience\s+it\s+)?(?:on|in|w)\s+(\d{2}mm|4k|[23]d|imax|4dx)\s*$""".r
  private val FormatBracketTag = """\s*\[[^\]]*\]\s*$""".r
  // A bare "Dub" names the version as "Dubbed" does ("Kung Fu Soccer (English Dub)", Odeon), but not inside a restored
  // print's note ("(English Dub, 4K Restoration)"), whose edition the search strip takes and the card keeps.
  private val FormatParenTag   =
    """(?i)\s*\((?:[^)]*\b(?:2D|3D|IMAX|DOLBY|ATMOS|4DX|dubbing|dubb?(?![^)]*restor)|napisy|lektor|dubbed|subtitled|subtitles|35mm|70mm|4K(?!\s*restor)|OV|OmU|OmeU|Originalversion|D-?BOX)\b[^)]*)\)\s*$""".r
  // German venues spell the original version out in brackets — "Verity (Original English Version)", "The Rocky
  // Horror Picture Show (1975/Original English Version)" — and bracket a hyphenated screen, "Forgotten Island
  // (3-D)". Both are rewritten to their token's own word before the strips, inside brackets only: a bare "3-D" is
  // a film's own title ("Jaws 3-D").
  private val BracketedOriginalVersion  = """(?i)(?<=[(/])\s*original\s+(?:english\s+)?version\s*(?=\))""".r
  private val BracketedHyphenatedScreen = """(?i)\(\s*([234])-D\s*\)""".r
  // Kino am Raschplatz abbreviates the Originalfassung "OF" behind the film ("Swan Song OF"): read as its synonym OV.
  // Upper-case only and behind a lower-case letter, so a title's own "of" stays ("Making Of", a shouted "BEST OF").
  private val OriginalfassungSuffix = """(?<=\p{Ll})\s+OF\s*$""".r
  // Corso Stuttgart bills the version as a phrase, "Forgotten Island in (Original English Version)": its "in" goes
  // with it. Lower-case only — a title's own last word is capitalised ("Let Me In").
  private val OriginalVersionPreposition = """(?<=\S)\s+in\s+(?=\((?i:\s*original\s+(?:english\s+)?version\s*)\))""".r
  // The showing's notes a box office bills behind the title, none of them a badge. A BBFC certificate — "Digger
  // (15)", "Digger - Cert 15", "EOS - Monet (Cert. TBC)" — with the running time or short year it runs on into ("(15)
  // 129 mins", "(15) 26"); a release year between them stays the title's ("Bad Apples (15) (2026) 100 mins" → "Bad
  // Apples (2026)"), for the year reading and the canonical year strip. And a German re-release mark — "(WA)", "(WA:
  // 2026)", "(Wiederaufführung)", or a box office's "(WA:" cut short. Each is a card's worth of split (Lanternhouse's
  // "Digger (15)", CineStar's "Catching Fire (OV) (WA)") if it stays.
  // The note shapes are TitleRulePlaceholders', which the title-rule table's query rows read too.
  private val NoteShape = services.titles.rules.TitleRulePlaceholders.all
  private val CertificateNote =
    (s"""(?i)(?<=\\S)\\s*(?<note>${NoteShape("CERT_NOTE")})(?<year>\\s*\\(\\s*(?:19|20)\\d{2}\\s*\\))?""" +
      // behind a certificate only a confirmed time ("Wicker (15) 105 mins"): "(15) 180 mins TBC" stays the search strip's,
      // as the ingest never read it — read, its unconfirmed 180 minutes lost Bridport's NT Live "The Motive and the Cue"
      s"""(?:\\s+(?<mins>\\d{2,3})\\s*mins?|\\s+\\d{2})?\\s*$$""").r
  /** The certificate a [[CertificateNote]] names: its first certificate value ("12A" of "(12A TBC)"). */
  private val CertificateValue = s"""(?i)(?<![\\p{L}\\p{N}])${NoteShape("CERT")}(?![\\p{L}\\p{N}])""".r
  // A showing's note a box office closes between asterisks after the rest — Electric Palace Bridport's "Wicker (15) 105
  // mins *MATINEE*", "… *SUBTITLED MATINEE*": words only, spaced off the title, so a title's own asterisks ("M*A*S*H",
  // "Monet*", "B****") stay. Its version words still badge the showing.
  private val AsteriskNote = s"""(?<=\\S)\\s+${NoteShape("ASTERISK_NOTE")}\\s*$$""".r
  // …and the running time it brackets, confirmed or not: Bridport's "Screening: NTL - Hay Fever (12A TBC) (160 mins TBC)"
  // hid its certificate behind it. A number of minutes, so "Apollo 13" and "Sweet Sixteen (16)" stay.
  private val BracketedRunningTime = s"""(?i)(?<=\\S)\\s*\\(\\s*(?<mins>${NoteShape("RUNTIME_MINS")})\\s*\\)\\s*$$""".r
  private def minutesOf(runningTime: String): Option[Int] = runningTime.takeWhile(_.isDigit).toIntOption
  /** `t` without the BBFC certificate note a box office bills behind it ([[CertificateNote]]), the running time or
   *  short year it runs on into with it, a release year between them kept: "Digger - Cert 15" → "Digger". */
  def uncertified(t: String): String = CertificateNote.findFirstMatchIn(t).fold(t)(withoutCertificate(t, _)).trim
  private def withoutCertificate(t: String, note: scala.util.matching.Regex.Match): String =
    t.substring(0, note.start) + Option(note.group("year")).getOrElse("")
  private val ReReleaseMark = """(?i)(?<=\S)\s*\(\s*(?:WA(?:\s*:?\s*\d{2,4}|\s*:)?|Wiederauff(?:ü|ue)hrung)\s*\)?\s*$""".r
  /** A closed re-release mark inside the title, before a strand or a pipe ("Tribute von Panem (WA) - Kinderkino"). */
  private val ReReleaseBracket = """(?i)\s*\(\s*(?:WA(?:\s*:?\s*\d{2,4})?|Wiederauff(?:ü|ue)hrung)\s*\)(?=\s*\S)""".r
  // The same tags written IN FRONT of the title — "OV: Digger", "(OmU) Verity", "ATMOS/OV: Verity", "Dolby
  // Cinema: Die Odyssee", "3D: Forgotten Island", "engl. OV: Der Herr der Ringe", "OMU - Searching for Sugar Man":
  // brackets, a colon, or a spaced dash closing a run of nothing but format and version words (a version's
  // language qualifier, "engl.", among them). Only those words, so "Dune: Part Two" keeps its colon.
  private val LeadingWord = """(?:dolby\s+cinema|dolby|atmos|imax|4dx|4k|[23]d|ov|omu|omeu|df|engl\.?)"""
  private val LeadingWords = LeadingWord + """(?:(?:\s*[/,]\s*|\s+)""" + LeadingWord + """)*"""
  private val LeadingFormatTag =
    ("""(?i)^\s*(?:\(\s*""" + LeadingWords + """\s*\)\s*:?|""" + LeadingWords + """(?:\s*:|\s+[-–—]\s))\s*(?=\S)""").r
  // Underscore-glued format/version tag — some bilety24 portals (Forum Bolesławiec)
  // join the version word straight to the title with an underscore:
  // "Supergirl_dubbing", "Spider-Man. Całkiem nowy dzień_3D". Un-glue ONLY before a
  // known format/version word so a legitimate underscore ("Seans w ciemno_7.26",
  // the "_DKF"/"_FKS" programme tags) is left intact and those titles aren't re-split.
  private val GluedFormatUnderscore =
    ("(?i)_(?=" + FormatVersionWord + ")").r
  // Slash-glued version tag with no surrounding spaces — some bilety24 venues
  // (Kino Oskard) join it straight on: "Supergirl/dubbing", "…dzień/napisy".
  // Un-glue ONLY before a known version word (via the look-ahead), so a real
  // slashed title ("AC/DC", "Face/Off", "either/or") is never split.
  private val GluedFormatSlash =
    ("(?i)/(?=" + FormatVersionWord + ")").r
  // …or a pipe joins two of them, with no space at all — Gloria Kinocenter's "Avengers: Doomsday 3D|Atmos". Only
  // between two version words, so a title's own glued pipe is never split.
  private val GluedFormatPipe =
    ("(?i)(?<=(?<![\\p{L}\\p{N}])" + FormatVersionWord + ")\\|(?=" + FormatVersionWord + ")").r

  // A dash or a pipe glued to the version word after a space — "DIGGER -OmU" (a Cineamo venue), "Club Kid |2D|Nap"
  // (Centrum). Spaced out so the word drops like "Digger - OmU"; the space before it keeps a hyphenated title
  // ("Spider-Man") whole.
  private val GluedFormatSeparator =
    ("(?i)\\s[-–|](?=" + FormatVersionWord + ")").r
  // …or by a bare hyphen, with no space at all — "Glaube-OmU" (Kino Utopia, DE recording 2026-10-12). Only a German
  // version word in its own casing and at the very end, so "Spider-Man" and "X-Men" stay whole.
  private val GluedVersionHyphen = """(?<=\p{L})-(?=(?:OmeU|OmU|OV)$)""".r

  // Ukrainian-screening guard (see class doc). `DubLektorWord` are the guarded
  // trailing tokens; `UaWord` is the exact preceding token; `UaGuardedTag` matches
  // a whole `[..]`/`(..)` tag naming the UA dub/lektor version so it's kept intact.
  private val DubLektorWord = Set("dub", "dubb", "dubbing", "lektor", "lek")
  private val UaWord        = """(?i)^ukrai(?:[ńn]ski|nian)$""".r
  private val UaGuardedTag  = """(?i)ukrai(?:[ńn]ski|nian)\W+(?:dubb?(?:ing)?|lektor|lek)\b""".r

  /** The bare lower-cased word of a title token (paren/bracket/punctuation
   *  peeled, an exclamation mark behind it too: "ADAM OmeU!", never one standing alone, "KOSMOS !"), or `""` for an empty token. */
  private def bareWord(tok: String): String =
    tok.toLowerCase(Locale.ROOT).replaceAll("""[\[\]().,]|(?<=\w)!+$""", "")

  private def isDroppableTag(tok: String): Boolean = {
    val w = bareWord(tok)
    (w.isEmpty || FormatSeparators.contains(w) || FormatVersionWords.contains(w)) && !closesEarlierBracket(tok)
  }

  /** A token closing a bracket it did not open ("SUBS)" of "Lalka (+ ENG SUBS)") is the END of a bracketed
   *  tag the bracket strips did not take whole; dropping it alone left "Lalka (+ ENG" as the title. */
  private def closesEarlierBracket(tok: String): Boolean =
    (tok.count(c => c == ')' || c == ']')) > (tok.count(c => c == '(' || c == '['))

  /** "PL", Kino Cinema N's "pol" ("Lalka 2d pol") and Kino Ostrovia's "Polski" ("Adam / 2D Polski"). */
  private val LanguageQualifiers = Set("pl", "pol", "polski", "english")

  /** True when the trailing token is a bare "PL" qualifying the version word
   *  before it ("Lalka 2D PL", "… | DUBBING PL", "Lalka | 2D | PL" — ekobilet and
   *  MSI venues). Only then: a title that merely ends in "PL" ("Kino PL") has no
   *  format word in front and is left whole. Separators between the two are
   *  skipped; the PL itself yields no token. */
  private def isLanguageQualifier(toks: Vector[String]): Boolean =
    toks match {
      case init :+ last =>
        LanguageQualifiers.contains(bareWord(last)) &&
          init.reverseIterator.map(bareWord).find(w => w.nonEmpty && !FormatSeparators.contains(w))
            .exists(FormatVersionWords.contains)
      case _ => false
    }

  /** The version words that are also a title's own last word: "Mexico DF" is Mexico City (Distrito Federal), not
   *  Mexico's German version. "OV" is no title's word: "Digger OV" is Digger in its original version. */
  private val TitleWordVersions = Set("df")

  /** True when the trailing token is a bare [[TitleWordVersions]] word ending a one-word title: no separator, bracket
   *  or other format word marks it as a tag, and nothing but one word goes before it ("Mexico DF"). Behind a longer
   *  title it is the version ("The Odyssey OV", "Shaun das Schaf - Spuk im Kürbisfeld df"). */
  private def endsAOneWordTitle(toks: Vector[String]): Boolean =
    toks match {
      case init :+ last if TitleWordVersions(bareWord(last)) && last.forall(_.isLetter) =>
        init.map(bareWord).filter(w => w.nonEmpty && !FormatSeparators(w)) match {
          case Seq(only) => !FormatVersionWords(only) && init.lastOption.exists(_.forall(_.isLetterOrDigit))
          case _         => false
        }
      case _ => false
    }

  /** True when the trailing token is a dub/lektor word directly preceded by
   *  `ukraiński`/`ukrainian` — the Ukrainian version marker, kept (not stripped). */
  private def uaGuardedTail(toks: Vector[String]): Boolean =
    toks match {
      case _ :+ before :+ last => DubLektorWord.contains(bareWord(last)) && UaWord.findFirstIn(bareWord(before)).isDefined
      case _                   => false
    }

  /** Strip the trailing format/version tags a ticketing-portal title carries, so
   *  the same film's screening variants collapse to one title and merge. */
  def stripFormatTags(raw: String): String = extractFormatTags(raw)._1

  /** Like [[stripFormatTags]], but also returns the display [[FormatToken]]s
   *  recognised among the stripped tags, so a screening's version can surface as a
   *  `Showtime.format` badge. Tokens de-duplicated, ordered by first appearance
   *  left-to-right. Words with no version meaning (dolby, premiera, …) yield no
   *  token. A Ukrainian dub/lektor tag is kept whole (guard) and yields no token. */
  def extractFormatTags(raw: String): (String, List[String]) = { val p = peel(raw); (p.title, p.tokens) }

  /** What [[peel]] takes off a title: the clean title, its [[FormatToken]]s, and the box office's notes it peeled that are
   *  facts of the showing — a BBFC certificate ("Digger (15)", never "TBC") and a running time ("105 mins") — for the
   *  listing's own fields ([[TitleFacts]]: a country reads the certificate only where it is its rating system). */
  final case class Peeled(title: String, tokens: List[String], certificate: Option[String], runtimeMinutes: Option[Int])

  /** [[extractFormatTags]], with the certificate and running time it peels ([[Peeled]]). */
  def peel(raw: String): Peeled = {
    val spelled = BracketedHyphenatedScreen.replaceAllIn(
      BracketedOriginalVersion.replaceAllIn(
        OriginalfassungSuffix.replaceAllIn(OriginalVersionPreposition.replaceAllIn(raw, " "), " OV"), "OV"), "($1D)")
    val peeling = new Peeling(GluedFormatSeparator.replaceAllIn(GluedFormatPipe.replaceAllIn(GluedFormatSlash.replaceAllIn(
      GluedFormatUnderscore.replaceAllIn(GluedVersionHyphen.replaceAllIn(spelled.collapsedSpaces, " - "), " "), " "), " | "), " - "))
    var previous = ""
    while peeling.title != previous do {
      previous = peeling.title
      peeling.pass()
    }
    val tokens = spelled.toLowerCase(Locale.ROOT)
      .split("""[\s\[\]().,/|:_*!-]+""")
      .iterator
      .filter(peeling.dropped.contains)
      .flatMap(FormatToken.get)
      .distinct
      .toList
    // A peel can leave a library-style filing at the end it bared — "Rocky Horror Picture Show, The (WA)" — which the
    // tidy-up's fronting, run before the peel, saw with the mark still behind it.
    Peeled(TitleText.frontArticle(peeling.title), tokens, peeling.certificate.filterNot(_ == BbfcCertificate.Pending), peeling.runtime)
  }

  /** A title being peeled ([[peel]]): what is left of it (`title`), the format words taken off it (`dropped`), and the
   *  certificate and running time its notes gave. Each [[pass]] takes off what one round of the peel finds. */
  private final class Peeling(var title: String) {
    var certificate: Option[String] = Option.empty
    var runtime: Option[Int]        = Option.empty
    val dropped: scala.collection.mutable.Set[String] = scala.collection.mutable.Set.empty

    def pass(): Unit = {
      leadingTag()
      asteriskNote()
      runningTime()
      certificateNote()
      title = ReReleaseBracket.replaceAllIn(ReReleaseMark.replaceFirstIn(title, ""), "").trim
      // Tokens peeled inside a [..]/(..) tag also carry version meaning, so
      // capture them before deleting the tag — UNLESS the tag names the Ukrainian
      // dub/lektor version, which is kept whole so it stays its own card.
      // A tag that is the WHOLE title is the title — "[REC]", Balagueró's film, came out as no
      // title at all (US corpus 2026-10-01, served in Detroit and Omaha as an empty card).
      bracketTag(FormatBracketTag)
      bracketTag(FormatParenTag)
      // After the bracket peels, which can expose a format behind its preposition ("… in 2D (OV)" → "… in 2D").
      title = FormatPreposition.replaceAllIn(title, " $1")
      trailingTags()
    }

    private def leadingTag(): Unit = LeadingFormatTag.findFirstIn(title).foreach { tag =>
      captureTagWords(tag, dropped)
      title = title.substring(tag.length).trim
    }

    private def asteriskNote(): Unit = AsteriskNote.findFirstIn(title).foreach { note =>
      captureTagWords(note, dropped)
      title = AsteriskNote.replaceFirstIn(title, "").trim
    }

    private def runningTime(): Unit = BracketedRunningTime.findFirstMatchIn(title).foreach { m =>
      runtime = runtime.orElse(minutesOf(m.group("mins")))
      title = (title.substring(0, m.start) + title.substring(m.end)).trim
    }

    private def certificateNote(): Unit = CertificateNote.findFirstMatchIn(title).foreach { m =>
      certificate = certificate.orElse(CertificateValue.findFirstIn(m.group("note")).map(_.toUpperCase(Locale.ROOT)))
      runtime = runtime.orElse(Option(m.group("mins")).flatMap(minutesOf))
      title = withoutCertificate(title, m)
    }

    private def bracketTag(tags: scala.util.matching.Regex): Unit =
      tags.findFirstIn(title).filterNot(tag => UaGuardedTag.findFirstIn(tag).isDefined).filter(_.trim != title).foreach { tag =>
        captureTagWords(tag, dropped)
        title = tags.replaceFirstIn(title, "").trim
      }

    private def trailingTags(): Unit = {
      var toks = title.split(" ").filter(_.nonEmpty).toVector
      var dropping = true
      while dropping do toks match {
        case init :+ last if init.nonEmpty && (isDroppableTag(last) || isLanguageQualifier(toks)) && !uaGuardedTail(toks) && !endsAOneWordTitle(toks) =>
          captureTagWords(last, dropped)
          toks = init
        case _ => dropping = false
      }
      // Some portals glue the format tag to the title with a separator and a
      // space ("Straszny Film- 2D dubbing"): dropping the format words leaves a
      // dangling "Film-". Trim a trailing separator so the variants collapse.
      title = toks.mkString(" ").replaceAll("""\s*[-–—|/:,]+\s*$""", "").trim
    }
  }

  /** Record every [[FormatToken]]-bearing word in `chunk` (a single token or a
   *  whole `(...)`/`[...]` tag) into `out`. */
  private def captureTagWords(chunk: String, out: scala.collection.mutable.Set[String]): Unit =
    chunk.split("""[\s\[\]()/:,*]+""").iterator
      .map(bareWord)
      .filter(FormatToken.contains)
      .foreach(out.add)

  /** The [[FormatToken]]s named as whole words anywhere in `text` — a
   *  language/version line like "polski lektor" or "napisy polskie", which some
   *  cinemas expose as a detail-page field rather than a title suffix.
   *  De-duplicated and sorted for a stable order. */
  def formatTokensIn(text: String): List[String] = {
    val words = text.toLowerCase(Locale.ROOT).split("""[^\p{L}\p{N}]+""").toSet
    FormatToken.iterator.collect { case (w, t) if words.contains(w) => t }.toList.distinct.sorted
  }
}
