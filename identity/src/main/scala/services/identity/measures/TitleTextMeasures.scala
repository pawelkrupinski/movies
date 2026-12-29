package services.identity.measures

import java.util.Locale

import services.titles.{TitleContainment, TitleSeason}

import IdentityMeasures.*

/** A title's words and comparison keys as the measures read them: the words that count, the pieces a title breaks
 *  into, its years and seasons stripped, the qualifiers a pool's records bill, and the accent- and script-folded keys and
 *  forms every title relation compares.
 *  Part of [[IdentityMeasures]], which exports it. */
private[identity] object TitleTextMeasures {

  /** The runs of `billed` -- billings read into their words -- the films' titles are, each as its words, articles aside:
   *  each billing must hold the run (`agreement.Agreement.billedSpans` reads them off a cluster's listings). */
  def spansIn(billed: Seq[Seq[String]], films: Seq[Film]): Seq[Seq[String]] =
    if billed.isEmpty then Nil
    else {
      val bare = billed.map(withoutArticles)
      films.flatMap(_.titles).map(title => withoutArticles(TitleContainment.tokens(title)))
        .filter(words => words.nonEmpty && bare.forall(_.containsSlice(words))).distinct
    }

  private def withoutArticles(words: Seq[String]): Seq[String] = words.filterNot(LeadingArticles)

  /** Is the film named only WITHIN another candidate's title the listings bill whole -- every run of the billing its
   *  titles are, a strictly longer run of one of `others`' titles, articles aside (a title only an article longer is the
   *  same name)? PL "Kacper i Emma – najlepsi przyjaciele …" names the 2026 "Najlepsi przyjaciele" only as part of the
   *  2013 "Kacper i Emma: Najlepsi przyjaciele"; DE CineStar's "Herr der Ringe - Rückkehr des Königs (ext.)" names the
   *  2025 short "Herr der Ringe" only as the head of "Der Herr der Ringe - Die Rückkehr des Königs", its articles dropped.
   *  Over spans as [[spansIn]] finds them: `own` the film's, `others` every candidate's, this one's among them. */
  def namedWithinAnother(own: Seq[Seq[String]], others: Seq[Seq[Seq[String]]]): Boolean =
    own.nonEmpty && others.exists { other =>
      // a title not one of `own`'s that holds a span is strictly longer than it: of the span's length it would be the span
      val longer = other.filter(words => !own.contains(words))
      own.forall(span => longer.exists(_.containsSlice(span)))
    }
  /** The words two titles share that are a number, or longer than an article — no year, which dates rather than names. */
  private[identity] def sharedWords(a: String, b: String): Int = (countedWords(a).toSet intersect countedWords(b).toSet).size
  /** A title's words that count as naming something: a number, or a word longer than an article — no year. */
  private[identity] def countedWords(title: String): Seq[String] =
    TitleContainment.tokens(title).filterNot(YearWord.matches).filter(w => w.length > 3 || w.forall(_.isDigit))
  private[identity] def shareAWord(a: String, b: String): Boolean = sharedWords(a, b) > 0

  /** Is `a` a word-for-word cognate of `b` — as many words (two or more), each a spelling of the other's word in its place,
   *  at most half its letters re-spelt? A title translated between related languages: DE "Mein Opa der Bankräuber" of the
   *  Dutch "Mijn Opa de Bankrover", which shares no counted word with it. */
  private[identity] def cognateOf(a: String, b: String): Boolean = {
    val (as, bs) = (TitleContainment.tokens(a), TitleContainment.tokens(b))
    as.sizeIs >= 2 && as.size == bs.size && as.zip(bs).forall { case (x, y) =>
      tools.EditDistance.within(x, y, math.max(x.length, y.length) / 2) }
  }

  /** A title word that is a year ("1986" of "Legend (1986)"). */
  private[identity] val YearWord = """(?:18|19|20)\d\d""".r

  /** Does the title bill the print it screens — a 16, 35 or 70 mm gauge ("(35mm)", "[35mm]", "70mm", "on 35mm")? */
  private val PrintGauge = """(?i)(?<![\p{L}\d])(?:16|35|70)\s?mm(?![\p{L}\d])""".r
  def billsAPrint(title: String): Boolean = PrintGauge.findFirstIn(title).isDefined

  /** A running time in brackets, marked as minutes by a prime or an apostrophe ("97’", "97'", "97′")
   *  or by "min" — the only way a number in a title says it is a duration. One value, or none. */
  private val BracketedRuntime = """(?i)[(\[]\s*(\d{2,3})\s*(?:['’′]|min\.?|mins\.?)\s*[)\]]""".r
  def bracketedRuntime(titles: Seq[String]): Option[Int] =
    titles.iterator.flatMap(BracketedRuntime.findAllMatchIn).map(_.group(1).nn.toInt).filter(_ > 0).toSeq.distinct match { // `.nn`: the minutes group is mandatory
      case Seq(one) => Some(one)
      case _        => None
    }


  /** Which pieces of a title are its QUALIFIER rather than its work, LEARNED from how the film
   *  records of one family's pool bill each piece, and on which SIDE of the work: TMDB bills
   *  "Director's Cut" after many works ("Chocolate - Director's Cut", "The Great War: Director's
   *  Cut", "The Promise (Director's Cut)") and "The Final Cut" after Pink Floyd and Straw Dogs, as
   *  "Dark City: Director's Cut" and "Michael Mann's Manhunter: The Final Cut" do — so there they
   *  are the listings' qualifiers. A franchise LEADS its sequels ("Obcy: Przymierze", "Obcy:
   *  Romulus"), so under a banner ("Tani wtorek: Obcy") it is still the work. `companions`: for
   *  each piece, by its yearless key and whether it trails, how many distinct other pieces a record
   *  title bills it beside ([[Qualifiers.split]]). No edition, cut or banner word is known in
   *  advance. */
  final case class Qualifiers(companions: Map[(String, Boolean), Int], works: Set[Seq[String]] = Set.empty) {
    private def count(piece: Seq[String], trails: Boolean): Int = companions.getOrElse((piece.mkString, trails), 0)
    /** The listing's qualifier pieces, by key: each piece its whole title adds another to along one
     *  edge, which records bill on the same side beside at least two works — one is a coincidence,
     *  as a house's is ([[BannerHouses.learn]]) — and beside more than they bill the rest of the title on
     *  its side. A tie is no qualifier, and neither is a piece the listing publishes as its original
     *  title: the venue names it as the film ("Cineworld 30: The Dark Knight", originally "The Dark
     *  Knight", though TMDB also bills "Enter the World of Hans Zimmer: The Dark Knight"). Nor is a
     *  LEADING piece some record is titled whole when the rest carries no record's whole title: a
     *  work leads its sequels, so "Dracula (4K Restoration)" is Dracula however many TMDB bills after
     *  "Dracula" — nor a TRAILING one after a learned venue decoration, for the same reason: "KINO SENIORA |
     *  Primetime" is Primetime however many records bill "Primetime" after a work. Beside a work the piece stays a cut or an edition
     *  ("Dark City: Director's Cut"), whatever record carries it alone. */
    def of(l: MeasuredListing): Set[String] = if companions.isEmpty then Set.empty else memo.getOrElseUpdate(l.titleInputs, {
      val named = l.originalTitle.map(yearlessTokens(_).mkString)
      // A trailing piece only when what leads it is a learned venue decoration ("KINO SENIORA"): a rest
      // merely missing from these records may still be a work ("Dark City" of "Dark City: Director's Cut").
      lazy val undecorated = l.ownTitles.flatMap(l.decorations.strip).map(yearlessTokens).toSet
      def leavesNoWork(piece: Seq[String], rest: Seq[String], trails: Boolean) =
        works(piece) && !works.exists(work => rest.containsSlice(work)) && (!trails || undecorated(piece))
      l.ownTitles.flatMap(t => Qualifiers.split(t, l.shapesOfOwn(t))).collect {
        case (piece, rest, trails) if count(piece, trails) >= 2 && count(piece, trails) > count(rest, !trails) && !named.contains(piece.mkString) &&
            !leavesNoWork(piece, rest, trails) =>
          piece.mkString
      }.toSet
    })
    // By the titles it reads, hashed once per listing: a listing's own hash walks its decorations' whole learned set. Never
    // written while no record bills a piece beside another: `Unknown`, shared by every listing-listing relation of the
    // worker's life, would otherwise hold every title it ever related.
    private val memo = scala.collection.concurrent.TrieMap.empty[MeasuredListing.TitleInputs, Set[String]]
    /** How many listings' qualifiers it holds. */
    private[measures] def remembered: Int = memo.size
  }
  object Qualifiers {
    val Unknown: Qualifiers = Qualifiers(Map.empty)

    /** A title's pieces, each with the rest of the title and whether it TRAILS the rest: every
     *  delimited piece of it (its [[shapes]]) that is a token run along one of its edges, and the rest,
     *  both ways round, as yearless tokens ("Dark City: Director's Cut" → `director s cut` trailing
     *  `dark city`, and `dark city` leading `director s cut`). */
    def split(title: String, titleShapes: Seq[String]): Seq[(Seq[String], Seq[String], Boolean)] = {
      val whole = yearlessTokens(title)
      titleShapes.map(yearlessTokens).filter(p => TitleContainment.isTokenRun(p, whole)).flatMap { p =>
        val trails = !whole.startsWith(p)
        val rest   = if trails then whole.dropRight(p.length) else whole.drop(p.length)
        Seq((p, rest, trails), (rest, p, !trails))
      }.distinct
    }

    /** Learn from the candidate records one family's listings searched up, by their titles and
     *  original titles. */
    def learn(records: Seq[Film]): Qualifiers = {
      val titles = records.flatMap(_.ownTitles).distinct
      Qualifiers(records.flatMap(_.ownSplits).map { case (p, r, trails) => ((p.mkString, trails), r.mkString) }.distinct.groupMapReduce(_._1)(_ => 1)(_ + _),
        titles.map(yearlessTokens).filter(_.nonEmpty).toSet)
    }
  }

  /** Is `edition` a record of `work` under a qualifier: a later record one of whose own titles
   *  carries one of the work's as a delimited piece or a token run along one edge ("Radiohead X
   *  Nosferatu: A Symphony of Horror" of Murnau's "Nosferatu", whose record carries "Nosferatu: A
   *  Symphony of Horror")? A record with a title of the work's own is a namesake or a translation
   *  ("Die Puppe", 1975, originally "The Doll", is not an edition of Has's "Lalka", which TMDB
   *  also calls "The Doll"). Each title is read alone: an original title is a whole title, never
   *  a piece. */
  def editionOf(edition: Film, work: Film): Boolean = {
    val relations = edition.ownTitles.distinct.map(t => titleRelation(MeasuredListing(t), work).value)
    edition.year.exists(y => work.year.exists(_ <= y)) &&
      relations.exists(Set("segment", "decorated")) && !relations.exists(Rivalling)
  }

  /** The fewest letters a word needs to name something by itself, whole or as an inflected stem: "Kadr" of "Kino w
   *  Kadrze" (the venue's name), a director's surname a billing names ([[Film.directorSurnames]]: "Lang" of "Fritz Lang:
   *  M"), a word of a title billed in another language. */
  val StemLetters = services.titles.billing.NumberedTitles.StemLetters

  /** Where a title's own delimiters cut it into pieces ([[services.titles.billing.BillingPieces.Delimiter]]). */
  private[identity] val PieceBreak = services.titles.billing.BillingPieces.Delimiter
  /** A title's delimited pieces, its seasons and bracketed years out ([[services.titles.billing.BillingParse.pieces]]). */
  private[identity] def pieces(title: String): Seq[String] = services.titles.billing.BillingPieces.pieces(title)

  /** A year in brackets ("(2026)"): a screening's or a production's date, as a season is. */
  private[identity] val BracketedYear = services.titles.billing.NumberedTitles.BracketedYear
  /** `t` without its seasons and bracketed years: how a house bills a work, whatever it dates it by. */
  def withoutYears(t: String): String = services.titles.billing.BillingParse(t).yearless
  private[identity] def yearlessTokens(t: String): Seq[String] = TitleContainment.tokens(withoutYears(t))

  /** `t` with every season removed, so a season's end year is never read as a bracketed year. */
  def withoutSeasons(t: String): String = TitleSeason.without(t)

  // ── keys ─────────────────────────────────────────────────────────────────────────────


  /** A title or name as a comparison key: accents folded, lowercased, every non-letter and
   *  non-digit dropped. Script-preserving, rule-free: no title-specific canonicalisation. */
  def key(s: String): String =
    tools.TextNormalization.lettersAndDigitsOnly(tools.TextNormalization.deburr(withoutPossessives(s)).toLowerCase(Locale.ROOT))

  /** A possessive "'s" dropped: venues write "Andre Rieu 2026 Christmas Concert" for TMDB's "Andre
   *  Rieu's …" (UK Odeon ×76 read it as a different title and vetoed the concert). Only after an
   *  apostrophe, straight or curly: "Schindlers" stays another spelling. */
  private[identity] def withoutPossessives(s: String): String = firstApostrophe(s) match {
    // Most titles carry no apostrophe, and the pattern needs one: they skip the regex (every key and word split asks),
    // and the rest are searched from their first, the letter before it read through the region's transparent bound.
    case -1    => s
    case first =>
      val possessives = Possessive.matcher(s).region(first, s.length).useTransparentBounds(true)
      val kept        = new java.lang.StringBuilder(s.length)
      while possessives.find() do possessives.appendReplacement(kept, ""): Unit
      possessives.appendTail(kept).toString
  }
  private val Possessive = java.util.regex.Pattern.compile("(?<=\\p{L})['\u2019][sS]\\b")
  /** Where `s`'s first apostrophe, straight or curly, stands; -1 when it has none. */
  private def firstApostrophe(s: String): Int = {
    val (straight, curly) = (s.indexOf('\''), s.indexOf('\u2019'))
    if straight < 0 then curly else if curly < 0 then straight else math.min(straight, curly)
  }

  /** [[key]] of the title spelt in Latin letters: Cyrillic transliterated letter by letter, as
   *  Polish venues list Ukrainian films ("Potyag Chervona ruta" for "Потяг «Червона Рута»"). Only an
   *  EQUAL transliteration names a title: one letter-by-letter scheme, no fuzzing. */
  def latinKey(s: String): String = key(s.flatMap(c => Cyrillic.getOrElse(c.toLower, c.toString)))
  /** [[key]] with the two spellings a venue swaps for a record's own folded: a billing's "&" read as the "and" the
   *  record spells out, in the record's language ("Sinn & Sinnlichkeit" is TMDB's "Sinn und Sinnlichkeit", "Music &
   *  Lyrics" its "Music and Lyrics"), and a record's "ß" as the "ss" an upper-case billing writes for it ("DER RHEIN
   *  FLIESST INS MITTELMEER" is "Der Rhein fließt ins Mittelmeer", [[sharpSKey]]). Asked only where the LISTING writes
   *  the "&" ([[TitleForm.ampersand]]): a billing spelling out a record's "&" is read as before. */
  def spellingKey(s: String): String =
    TitleContainment.tokens(withoutPossessives(s.toLowerCase(Locale.ROOT).replace("ß", "ss").replace("&", " and ")))
      .map(word => if Conjunctions(word) then "and" else word).mkString
  /** [[key]] with only the "ß" read as "ss": a record's "ß" folds no "und" of a billing into its "&" — DE "… Agnes und
   *  Amir" ×56 is no exact billing of Hufnagel's "… außergewöhnliche Freundschaft von Agnes & Amir" (measure 41347266388:
   *  named so, it was kept apart from the bare "Lieblingsmenschen" ×30 their feed link held to that film). */
  def sharpSKey(s: String): String = key(s.replace("ß", "ss").replace("ẞ", "SS"))
  /** "And" in each language a country bills in. */
  private val Conjunctions = Set("and", "und", "y", "i", "et")

  private val Cyrillic: Map[Char, String] = tools.TextNormalization.CyrillicShared ++ Map(
    'г' -> "g", 'є' -> "ye", 'ё' -> "yo", 'ї' -> "yi", 'й' -> "y", 'ю' -> "yu", 'я' -> "ya")

  /** One title's comparison forms, each computed on first use: the same titles are compared across
   *  a whole family pool, and normalising them again per pair was nearly all of a resolve's time. */
  private[identity] final case class TitleForm(text: String) {
    lazy val key: String            = IdentityMeasures.key(text)
    lazy val words: Seq[String]     = IdentityMeasures.words(text)
    lazy val wordSet: Set[String]   = words.toSet
    /** Its words without the author's credit closing it ([[IdentityMeasures.creditedWork]]: "Fallen Angels by Noël
     *  Coward" is "fallen angels"), its [[words]] when it has none: once per title, as the credit's regex was nearly a
     *  quarter of a resolve when every (listing, film) pair re-ran it. */
    lazy val creditedWords: Seq[String] = IdentityMeasures.creditedWork(text).fold(words)(IdentityMeasures.words)
    lazy val yearlessWords: Seq[String] = yearlessTokens(text)
    lazy val yearless: String       = yearlessWords.mkString
    lazy val latinKey: String       = IdentityMeasures.latinKey(text)
    /** Does it write an "&" (a billing's for the record's "and") or an "ß" (a record's for the billing's "ss"): its
     *  [[spellingKey]] asked then. */
    lazy val ampersand: Boolean     = text.contains('&')
    lazy val sharpS: Boolean        = text.contains('ß')
    lazy val spellingKey: String    = TitleTextMeasures.spellingKey(text)
    lazy val sharpSKey: String      = TitleTextMeasures.sharpSKey(text)
    /** Its words with the numbers a part word spells out in digits, run together — "diunaczesc3" of "Diuna: Część
     *  trzecia", as "Diuna: część 3" bills it ([[services.titles.billing.NumberedTitles.spelledPartNumbers]]); empty for a title
     *  numbering no part, whose [[key]] says all. */
    lazy val partKey: String        =
      if !words.exists(services.titles.billing.NumberedTitles.PartWordTokens) then "" else services.titles.billing.NumberedTitles.spelledPartNumbers(words).mkString
    /** Its words after a leading article ([[LeadingArticles]]), when it has one — what a venue that drops the article lists. */
    lazy val afterArticle: Option[Seq[String]] = Some(withoutLeadingArticle(words)).filter(_.sizeIs < words.size)
    /** The title before a trailing bracketed gloss, keyed — "TKT (T'inquiète)" is "TKT" too. */
    lazy val unglossedKey: Option[String] =
      TrailingGloss.findFirstMatchIn(text).map(m => IdentityMeasures.key(m.group(1).nn)).filter(k => k.nonEmpty && k != key) // `.nn`: the gloss's head group is mandatory
  }
  private val TrailingGloss = """^(.*\S)\s*\([^()]*\)\s*$""".r
  /** Articles a title may lead with that a venue drops — English, German, French, Spanish, Italian: DE "Camp der
   *  Verlorenen" bills TMDB's "Das Camp der Verlorenen". ONE list for every rule that reads a title without its article:
   *  the measures' article-less exact title ([[TitleForm.afterArticle]]) and the agreement's naming
   *  ([[services.identity.agreement.Agreement]]). */
  val LeadingArticles: Set[String] = services.titles.TitleText.Articles
  /** A title's words without the article it leads with ([[LeadingArticles]]) — when a word is left beside it. */
  def withoutLeadingArticle(words: Seq[String]): Seq[String] =
    words match {
      case article +: rest if rest.nonEmpty && LeadingArticles(article) => rest
      case _                                                           => words
    }

  private[identity] def words(s: String): Seq[String] = TitleContainment.tokens(withoutPossessives(s))
}
