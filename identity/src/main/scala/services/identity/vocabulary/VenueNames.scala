package services.identity.vocabulary

import scala.util.hashing.MurmurHash3

/**
 * The people a venue's OWN text names — its synopsis and its cast field — as [[CastEvidence]] reads them: each pair of
 * neighbouring words of a run of capitalised words ("Marcin Dorociński", "Bolesława Prusa", a hyphened part in lower
 * case among them: "Na Hong-jin", "Bong Joon-ho"), folded (accents off, `ł` as
 * `l`, lower case) and hashed; in a cast field, whose entries are names whatever their case, every pair of an entry's
 * neighbouring words. A comma, bracket, quote or line keeps two runs apart, a space, hyphen, apostrophe or full stop
 * does not ("Richard E. Grant", "Glynn-Carney"). Held as the sorted hashes, never the text: a corpus holds one per
 * listing, and a synopsis names a handful of people among hundreds of words.
 */
final class VenueNames private (pairs: Array[Int]) extends SortedHashes[VenueNames](pairs) derives CanEqual {
  protected def holding(sorted: Array[Int]): VenueNames = if sorted.isEmpty then VenueNames.None else new VenueNames(sorted)
  protected def unit: String = "pairs"

  /** Does the text name `name` WHOLE: two words at least, every pair of its neighbouring words held — never a surname
   *  alone, nor a first name. */
  def names(name: String): Boolean = holdsAll(VenueNames.pairsOf(name))
}

object VenueNames {
  val None: VenueNames = new VenueNames(Array.emptyIntArray)

  /** The names `texts` (a synopsis, a description) and `cast` (a cast field's entries) hold. */
  def of(texts: Iterable[String], cast: Iterable[String] = Nil): VenueNames = {
    val found = scala.collection.mutable.ArrayBuilder.make[Int]
    texts.foreach(text => collect(text, Words.Capitalised, found))
    cast.foreach(name => collect(name, Words.All, found))
    val all = found.result()
    if all.isEmpty then None else new VenueNames(SortedHashes.sortedDistinct(all, all.length))
  }

  /** Names as [[VenueNames.hashes]] gave them. */
  def ofHashes(hashes: Seq[Int]): VenueNames = if hashes.isEmpty then None else new VenueNames(SortedHashes.of(hashes))

  /** The hashed pairs of `name`'s neighbouring words, case aside: a name of one word has none. */
  private[identity] def pairsOf(name: String): Array[Int] = {
    val found = scala.collection.mutable.ArrayBuilder.make[Int]
    collect(name, Words.All, found)
    found.result()
  }

  /** A letter folded as `TextNormalization.deburr` and lower case fold it — accents off, `ł` as `l` — looked up for the
   *  Latin letters, which is every name a venue in these countries prints; any other only lower-cased. */
  private[identity] def fold(c: Char): Char = if c < Folded.length then Folded(c) else Character.toLowerCase(c)
  // every code below U+0250 folds to exactly one char (VenueNamesSpec holds it)
  private val Folded: Array[Char] = Array.tabulate(0x0250)(code =>
    tools.TextNormalization.deburr(code.toChar.toString).toLowerCase(java.util.Locale.ROOT).charAt(0))

  private def pairHash(a: Int, b: Int): Int = MurmurHash3.finalizeHash(MurmurHash3.mixLast(MurmurHash3.mix(0x4e616d65, a), b), 2)

  /** Characters a run of words goes on over: a name's spaces, hyphens, apostrophes and an initial's full stop. */
  private def joins(c: Char): Boolean = Character.isWhitespace(c) && c != '\n' && c != '\r' || c == '-' || c == '\'' || c == '’' || c == '.'

  /** Which words of a text its runs are read over. */
  private enum Words derives CanEqual { case All, Capitalised }

  /** Every pair of neighbouring words of each run of `text`, by hash — of the `words` asked for. */
  private def collect(text: String, words: Words, into: scala.collection.mutable.ArrayBuilder[Int]): Unit =
    new Runs(words, into).read(text)

  /** The end of the word of letters and digits starting at `from` in `text`. */
  private[identity] def wordEnd(text: String, from: Int): Int = {
    @scala.annotation.tailrec def past(end: Int): Int = if end < text.length && Character.isLetterOrDigit(text.charAt(end)) then past(end + 1) else end
    past(from)
  }

  /** The folded word `text(from until to)`'s hash, as its String's would be, built char by char: no word is copied. */
  private[identity] def foldedHash(text: String, from: Int, to: Int): Int = {
    @scala.annotation.tailrec def hashed(i: Int, h: Int): Int = if i < to then hashed(i + 1, 31 * h + fold(text.charAt(i))) else h
    hashed(from, 0)
  }

  /** A walk along a text's runs of words ([[collect]]), the pairs of neighbouring words put `into` as it goes. */
  private final class Runs(words: Words, into: scala.collection.mutable.ArrayBuilder[Int]) {
    private var previous = 0          // the previous word's hash, while it stands beside the next in one run
    private var inRun    = false

    def read(text: String): Unit = {
      @scala.annotation.tailrec def from(i: Int): Unit =
        if i < text.length then {
          val c = text.charAt(i)
          if Character.isLetterOrDigit(c) then from(word(text, i))
          else { between(c); from(i + 1) }
        }
      from(0)
    }

    /** Reads the word starting at `from`, returning its end. */
    private def word(text: String, from: Int): Int = {
      val end = wordEnd(text, from)
      // the run's last word ended at a hyphen: a name's lower-case part follows it ("Bong Joon-ho")
      val hyphened = from > 0 && text.charAt(from - 1) == '-'
      // prose: skipped unread, and it ends the run
      if words == Words.Capitalised && !Character.isUpperCase(text.charAt(from)) && !(inRun && hyphened) then inRun = false
      else {
        val h = foldedHash(text, from, end)
        if inRun then into += pairHash(previous, h)
        previous = h; inRun = true
      }
      end
    }

    private def between(c: Char): Unit = if !joins(c) then inRun = false
  }
}
