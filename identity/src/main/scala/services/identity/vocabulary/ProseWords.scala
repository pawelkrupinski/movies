package services.identity.vocabulary

/**
 * The words a text CAPITALISES — the people, places and names a venue's synopsis and a film's description share whatever
 * language each is in — each as its first [[ProseWords.Stem]] letters, folded as [[VenueNames]] folds a name (accents
 * off, `ł` as `l`, lower case) and hashed: inflection and spelling keep the stem, so Polish "Belgii" is English
 * "Belgium", "Eliasa" is "Elias". A word shorter than [[ProseWords.Shortest]] letters says nothing ("I", "Mr"). Held as
 * the sorted hashes, never the text: a corpus holds one per listing and per film read, and a description capitalises a
 * handful of its words.
 */
final class ProseWords private (stems: Array[Int]) extends SortedHashes[ProseWords](stems) derives CanEqual {
  protected def holding(sorted: Array[Int]): ProseWords = ProseWords.held(sorted)
  protected def unit: String = "words"
}

object ProseWords {
  val None: ProseWords = new ProseWords(Array.emptyIntArray)

  /** The letters of a word its stem keeps. */
  val Stem = 4
  /** The fewest letters a word read has. */
  val Shortest = 3

  /** The words a venue's prose capitalises, a sentence's first word left out: capitalised whatever it is ("When", "Gdy",
   *  "Die"), it names nothing. */
  def ofProse(texts: Iterable[String]): ProseWords = of(texts, capitalisedOnly = true, sentenceFirst = false)

  /** The words a film's description capitalises, a sentence's first word too: what a venue's synopsis is compared WITH
   *  reads as much of it as there is. */
  def ofDescription(texts: Iterable[String]): ProseWords = of(texts, capitalisedOnly = true, sentenceFirst = true)

  /** Every word of `texts`, whatever its case: a title's, a person's name. */
  def ofWords(texts: Iterable[String]): ProseWords = of(texts, capitalisedOnly = false, sentenceFirst = true)

  /** Words as [[ProseWords.hashes]] gave them. */
  def ofHashes(hashes: Seq[Int]): ProseWords = held(SortedHashes.of(hashes))

  private def held(stems: Array[Int]): ProseWords = if stems.isEmpty then None else new ProseWords(stems)

  /** A character ending a sentence: the next word is its first. */
  private def endsASentence(c: Char): Boolean = c == '.' || c == '!' || c == '?' || c == ':' || c == ';' || c == '\n' || c == '\r'

  private def of(texts: Iterable[String], capitalisedOnly: Boolean, sentenceFirst: Boolean): ProseWords = {
    val stems = new Stems
    texts.foreach(text => collectStems(text, capitalisedOnly, sentenceFirst, stems))
    held(stems.sortedDistinct)
  }

  /** The stems' hashes as they are found: grown as needed, never boxed. */
  private final class Stems {
    private var found = new Array[Int](16)
    private var count = 0
    def add(hash: Int): Unit = {
      if count == found.length then found = java.util.Arrays.copyOf(found, count * 2)
      found(count) = hash; count += 1
    }
    def sortedDistinct: Array[Int] = SortedHashes.sortedDistinct(found, count)
  }

  /** Where the word of `text` starting at `start` ends: the first index past its letters. */
  private def wordEnd(text: String, start: Int): Int = {
    @scala.annotation.tailrec def past(j: Int): Int = if j < text.length && Character.isLetter(text.charAt(j)) then past(j + 1) else j
    past(start)
  }

  /** The stem of each word of `text` it counts ([[isCounted]]), added to `stems` as its hash. */
  private def collectStems(text: String, capitalisedOnly: Boolean, sentenceFirst: Boolean, stems: Stems): Unit =
    collectFrom(text, 0, first = true, capitalisedOnly, sentenceFirst, stems)

  /** [[collectStems]] from index `i` on; `first`: the next word opens a sentence. */
  @scala.annotation.tailrec
  private def collectFrom(text: String, i: Int, first: Boolean, capitalisedOnly: Boolean, sentenceFirst: Boolean, stems: Stems): Unit =
    if i < text.length then {
      val c = text.charAt(i)
      if Character.isLetter(c) then {
        val j = wordEnd(text, i)
        if isCounted(j - i, c, first, capitalisedOnly, sentenceFirst) then stems.add(stemHash(text, i, j))
        collectFrom(text, j, first = false, capitalisedOnly, sentenceFirst, stems)
      } else collectFrom(text, i + 1, first || endsASentence(c), capitalisedOnly, sentenceFirst, stems)
    }

  /** Is a word of `length` letters opening with `initial` counted — one opening a sentence when `first`? */
  private def isCounted(length: Int, initial: Char, first: Boolean, capitalisedOnly: Boolean, sentenceFirst: Boolean): Boolean =
    length >= Shortest && (!capitalisedOnly || Character.isUpperCase(initial)) && (sentenceFirst || !first)

  /** The folded stem's hash of the word `text(from until to)`, as its String's would be, built char by char: no word is
   *  copied. */
  private def stemHash(text: String, from: Int, to: Int): Int = {
    @scala.annotation.tailrec def hashed(k: Int, h: Int): Int = if k < from + Stem && k < to then hashed(k + 1, 31 * h + VenueNames.fold(text.charAt(k))) else h
    hashed(from, 0)
  }
}
