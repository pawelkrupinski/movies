package services.identity.vocabulary

/** A film's top-billed cast as the cast MISMATCH reads it: each name of two words or more in
 *  Latin letters as its unordered pairs ([[ListedCast.pairsOf]]). Held as ONE array, each name its count of pairs and
 *  then the pairs (`[2, a, b, 1, c]` for the names `a b` and `c`): a model holds one record per candidate film, and an
 *  array per name cost about 190 bytes more per cast than the pairs themselves (2026-12-08, docs/design/identity-model-memory.md). */
final class FilmCast private (private val held: Array[Int]) {
  /** How many of its names `listed` names. */
  def namedBy(listed: ListedCast): Int = {
    // a walk of the array itself, no collection per call: every listing of a family asks it of every candidate's cast
    var at    = 0
    var named = 0
    while (at < held.length) {
      val until = at + 1 + held(at)
      if (listed.namesPairs(held, at + 1, until)) named += 1
      at = until
    }
    named
  }
  /** Each name's pairs, as a stored record keeps them ([[FilmCast.ofPairs]]). */
  def pairs: Seq[Seq[Int]] = names.map((from, until) => held.slice(from, until).toSeq)
  override def equals(other: Any): Boolean = other match {
    case that: FilmCast => java.util.Arrays.equals(held, that.held)
    case _              => false
  }
  /** What `java.util.Arrays.deepHashCode` gave the cast held as an array per name: the hash any map of records had. */
  override def hashCode: Int = {
    var at   = 0
    var hash = 1
    while (at < held.length) {
      val until = at + 1 + held(at)
      var own   = 1
      var pair  = at + 1
      while (pair < until) { own = 31 * own + held(pair); pair += 1 }
      hash = 31 * hash + own
      at   = until
    }
    hash
  }
  override def toString: String = s"FilmCast(${names.size})"

  /** Where each name's pairs lie in [[held]]: from, until. */
  private def names: Seq[(Int, Int)] =
    Iterator.iterate(0)(at => at + 1 + held(at)).takeWhile(_ < held.length).map(at => (at + 1, at + 1 + held(at))).toSeq
}

object FilmCast {
  /** A cast as [[FilmCast.pairs]] gave it. */
  def ofPairs(pairs: Seq[Seq[Int]]): Option[FilmCast] = Option.when(pairs.nonEmpty)(new FilmCast(held(pairs)))

  /** `None` unless TMDB bills [[ListedCast.Names]] names or more in Latin letters: a Greek or Japanese record's cast is
   *  another spelling of the names a venue transliterates. */
  def of(names: Seq[String]): Option[FilmCast] = {
    val latin = names.distinct.filter(_.forall(c => !Character.isLetter(c) || c < 0x0250)).map(ListedCast.pairsOf).filter(_.nonEmpty)
    Option.when(latin.sizeIs >= ListedCast.Names)(new FilmCast(held(latin.map(_.toSeq))))
  }

  /** `names` laid out as [[FilmCast]] holds them: each name's count of pairs, then its pairs. */
  private def held(names: Seq[Seq[Int]]): Array[Int] =
    names.flatMap(name => name.size +: name).toArray
}
