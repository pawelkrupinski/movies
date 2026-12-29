package services.movies

import models.{StoredMovieRecord, TmdbId}

import models.{Showtime, SourceData}
import services.identity.measures.ResolverDecision

/**
 * Renders WHAT differs between two corpora, for the clue on a failed
 * whole-corpus assertion.
 *
 * Every spec that compares two corpora needs this and none of them can use a
 * plain `shouldBe` message: the values are thousands of records deep, and
 * ScalaTest's rendering of two unequal `Seq[StoredMovieRecord]`s is a wall of
 * text whose first several hundred characters are identical. Diffing field by
 * field is the difference between "these differ somewhere" and "slot X's runtime
 * is 125 here and 98 there".
 *
 * Shared because three specs ask the same question of three different axes —
 * `ScrapeOrderDeterminismSpec` across arrival orders, `ReScrapeIdempotencySpec`
 * across a settle, `CountryConvergenceBehaviour` across both — and a copy per
 * spec drifts into three different ideas of which fields are worth printing.
 */
object CorpusDiff {

  /** Each take a pass ended Pending with, its listings and what it awaits, sorted so two passes' lines compare, capped.
   *  What the film diff cannot say: `tmdbTake` differing names no question, and PL #798 and #824 ("Tajemnica
   *  śpiewających ptaków", provisional in one pass of two, at rest) left nothing else to go on. */
  def awaiting(pending: Seq[(Seq[String], Set[String])], limit: Int = 500): Seq[String] = {
    val lines = pending.filter(_._2.nonEmpty).map { case (listings, questions) =>
      s"${listings.sorted.take(3).mkString(" | ")} awaits ${questions.toSeq.sorted.take(6).mkString("; ")}" }.sorted
    lines.take(limit) ++ Option.when(lines.sizeIs > limit)(s"…and ${lines.size - limit} more take(s)")
  }

  /** Each listing whose stored film is not the one the model takes: `stored` (film title, listing, its stored tmdb id),
   *  `model` (listing -> the model's film and its headline). Whether a next day's move was the corpus lagging the model
   *  (named here) or the model lagging a whole resolve (nothing here), Verify scrape recording #14's Germany could not say. */
  def modelAhead(stored: Seq[(String, String, Option[TmdbId])], model: Map[String, (Option[TmdbId], String)], limit: Int = 40): Seq[String] = {
    val lines = stored.flatMap { case (title, listing, tmdb) =>
      val taken = model.get(listing)
      Option.when(!taken.exists(_._1 == tmdb))(
        s"'$title' ← $listing: stored ${tmdb.fold("no film")(id => s"tmdb $id")}, the day-one model takes ${taken.fold("no decision")(_._2)}")
    }
    lines.take(limit) ++ Option.when(lines.sizeIs > limit)(s"…and ${lines.size - limit} more listing(s)")
  }

  /** Each listing whose take CROSSED A DENIAL between two days: a film taken on one day, the cluster `Vetoed` on the
   *  other -- a denial whose corpus threshold (a tag's or a banner's spread) the new day crossed, either way. `dayOne`
   *  and `dayTwo` map each listing to the model's decision; a listing only one day holds crossed nothing. Sorted.
   *  Verify scrape recording #96: PL "24. Festiwal TERRA - NOWA ZELANDIA - W POSZUKIWANIU KIWI" took "W." on day one,
   *  and the tag denial cured it on day two -- a one-day wrong take this names instead of hiding
   *  (docs/design/single-letter-search.md). */
  def denialCrossings(dayOne: Map[String, ResolverDecision], dayTwo: Map[String, ResolverDecision]): Seq[String] = {
    def vetoed(d: ResolverDecision) = d.basis == ResolverDecision.Basis.Vetoed
    def why(d: ResolverDecision)    = d.explanation.headOption.fold("")(line => s": $line")
    dayOne.toSeq.flatMap { case (listing, first) =>
      dayTwo.get(listing).collect {
        case next if first.film.isDefined && vetoed(next) => s"$listing: day one took ${first.headline}, day two vetoes it${why(next)}"
        case next if vetoed(first) && next.film.isDefined => s"$listing: day one vetoed${why(first)}, day two takes ${next.headline}"
      }
    }.sorted
  }

  private def short(x: Any): String = {
    val t = x.toString
    if t.length > 140 then s"${t.take(140)}…(len ${t.length})" else t
  }

  /** Field-by-field difference between two record sets, `labelA`/`labelB` naming
   *  the two sides in the output (e.g. "iter0"/"iter3", "before"/"after"). Empty
   *  string when they match.
   *
   *  Led by WHICH fields differ and on how many films, so the first line says where to look; then the
   *  films only one side made, each with the listings it holds (the fold that differs is the story, and
   *  its title alone does not say which venue's listing went where); then the first `limit` differing
   *  films field by field, and how many more there are. */
  def records(a: Seq[StoredMovieRecord], b: Seq[StoredMovieRecord],
              labelA: String = "0", labelB: String = "1", limit: Int = 20): String = {
    val namesakesA = a.groupBy(keyOf)
    val namesakes  = b.groupBy(keyOf)
    val differing: Seq[(Seq[String], Seq[String])] =
      a.filter(r => namesakes.contains(keyOf(r))).flatMap(ra => filmDifference(ra, counterpart(ra, namesakes(keyOf(ra))), labelA, labelB))
    val tally = differing.flatMap(_._1).groupMapReduce(identity)(_ => 1)(_ + _).toSeq.sortBy { case (field, n) => (-n, field) }
    val header = Option.when(differing.nonEmpty)(
      s"${differing.size} film(s) differ — ${tally.map { case (field, n) => s"$field ×$n" }.mkString(", ")}")
    (header.toSeq ++ only(a, namesakes, labelA, limit) ++ only(b, namesakesA, labelB, limit) ++ differing.take(limit).flatMap(_._2) ++
      Option.when(differing.sizeIs > limit)(s"…and ${differing.size - limit} more film(s) differ")).mkString("\n")
  }

  private def keyOf(r: StoredMovieRecord) = (r.title, r.year)

  /** The films `side` holds that `other` has no namesake of, each with its listings, up to `limit`. */
  private def only(side: Seq[StoredMovieRecord], other: Map[(String, Option[Int]), Seq[StoredMovieRecord]], label: String, limit: Int) = {
    val alone = side.filterNot(r => other.contains(keyOf(r)))
    if alone.isEmpty then Nil
    else s"${alone.size} film(s) only in $label:" +: (alone.take(limit).map(r => s"  '${r.title}' (${r.year}) ← ${listingsOf(r)}") ++
      Option.when(alone.sizeIs > limit)(s"  …and ${alone.size - limit} more film(s)"))
  }

  /** One film's field names (for the tally) and its lines, or none when the two sides' records agree. */
  private def filmDifference(ra: StoredMovieRecord, rb: StoredMovieRecord, labelA: String, labelB: String): Option[(Seq[String], Seq[String])] = {
    val ea = ra.record; val eb = rb.record
    // every field of the record but its per-source `data` (diffed below), by its name: a fixed list of them hid PL
    // #798's `tmdbTake` (a pass ending with the take Pending), and the FILMS axis printed its header alone
    val scalars = ea.productElementNames.zip(ea.productIterator.zip(eb.productIterator)).collect {
      case (n, (x, y)) if x != y && n != "data" => n -> s"  scalar $n: $labelA=${short(x)} $labelB=${short(y)}"
    }.toSeq
    val srcDiffs = (ea.data.keySet ++ eb.data.keySet).toSeq.sortBy(_.displayName).flatMap { src =>
      (ea.data.get(src), eb.data.get(src)) match {
        case (Some(da), Some(db)) if da != db => Some(sourceDifference(src.displayName, da, db, labelA, labelB))
        case (Some(_), None) => Some(Seq(s"slot only in $labelA") -> s"  source '${src.displayName}': only in $labelA")
        case (None, Some(_)) => Some(Seq(s"slot only in $labelB") -> s"  source '${src.displayName}': only in $labelB")
        case _               => None
      }
    }
    Option.when(scalars.nonEmpty || srcDiffs.nonEmpty)(
      (scalars.map(_._1) ++ srcDiffs.flatMap(_._1)).distinct ->
        (Seq(s"record '${ra.title}' (${ra.year}):") ++ scalars.map(_._2) ++ srcDiffs.map(_._2)))
  }

  /** The fields one source's two slots disagree on, as the tally's names and the lines naming them. */
  private def sourceDifference(source: String, da: SourceData, db: SourceData, labelA: String, labelB: String): (Seq[String], String) = {
    val fields = Seq[(String, Any, Any)](
      ("title", da.title, db.title),
      ("synopsis.len", da.synopsis.map(_.length), db.synopsis.map(_.length)),
      // Compared as the names it holds: a re-billed cast is no difference.
      ("cast", SourceData.castSet(da.cast), SourceData.castSet(db.cast)), ("director", da.director, db.director),
      ("posterUrl", da.posterUrl, db.posterUrl), ("releaseYear", da.releaseYear, db.releaseYear),
      ("runtimeMinutes", da.runtimeMinutes, db.runtimeMinutes), ("countries", da.countries, db.countries),
      ("genres", da.genres, db.genres), ("filmUrl", da.filmUrl, db.filmUrl),
      ("showtimes.size", da.showtimes.size, db.showtimes.size), ("showtimes", da.showtimes, db.showtimes),
      // Every other field `SourceData.equals` reads, so a slot that differs always names its field (Germany's
      // order passes printed "source 'TMDB' differs:" and nothing: the difference was its titleSearches).
      ("rawTitle", da.rawTitle, db.rawTitle), ("originalTitle", da.originalTitle, db.originalTitle),
      ("englishTitle", da.englishTitle, db.englishTitle), ("trailerUrl", da.trailerUrl, db.trailerUrl),
      ("language", da.language, db.language), ("ageRating", da.ageRating, db.ageRating),
      // Only the entries that differ: a film's searches run to a dozen titles, past `short`'s cut.
      ("titleSearches", da.titleSearches.diff(db.titleSearches), db.titleSearches.diff(da.titleSearches))
    ).collect { case (n, x, y) if x != y => n -> s"      $n: $labelA=${short(x)} $labelB=${short(y)}" }
    fields.map(field => s"slot ${field._1}") -> s"  source '$source' differs:\n${fields.map(_._2).mkString("\n")}"
  }

  /** A film's cinema listings as a reader finds them: venue and the title it billed. */
  private def listingsOf(r: StoredMovieRecord): String =
    r.record.cinemaSlots.map { case (source, slot) =>
      s"${models.Source.cinemaOf(source).fold(source.displayName)(_.displayName)}: '${slot.rawTitle.orElse(slot.title).getOrElse("")}'"
    }.sorted.mkString("; ")

  /** `r`'s record among its `namesakes` on the other side (the records of its title and year): where
   *  several films share both (a relay the model keeps apart per venue, two same-titled secret
   *  screenings), the one of its id, so a diff pairs each film with itself rather than with whichever
   *  namesake a map kept last and reports differences no film has. The first when no id matches. */
  private def counterpart(r: StoredMovieRecord, namesakes: Seq[StoredMovieRecord]): StoredMovieRecord =
    namesakes.find(_.id == r.id).getOrElse(namesakes.head)

  /**
   * The first rendered row that differs, pinpointed at the character where the two
   * renderings part company.
   *
   * A rendered row is one enormous `toString`, and printing its first N characters
   * is worse than useless: the divergence that started all this differed in a
   * poster URL some 700 characters in, so both sides printed an identical-looking
   * 400-character prefix and the clue said, in effect, "these two identical things
   * are different". Seeking to the first differing offset and showing a window
   * around it turns that into the field name and both values.
   */
  def rows(a: Seq[Any], b: Seq[Any], labelA: String = "0", labelB: String = "1"): String = {
    val sizes = if a.size == b.size then "" else s"  sizes differ: $labelA=${a.size} $labelB=${b.size}\n"
    val firstDiff = a.iterator.zip(b.iterator).zipWithIndex
      .collectFirst { case ((x, y), index) if x != y => index -> pinpoint(String.valueOf(x), String.valueOf(y), labelA, labelB) }
    sizes + firstDiff.map { case (index, detail) => s"  row $index differs:\n$detail" }
      .getOrElse("  no row differs pairwise — the difference is in row COUNT or ORDER alone")
  }

  /** A window around the first character two renderings disagree on, so the clue
   *  shows the difference rather than a common prefix that hides it. */
  private def pinpoint(x: String, y: String, labelA: String, labelB: String): String = {
    val common = x.iterator.zip(y.iterator).takeWhile { case (c, d) => c == d }.size
    val from   = math.max(0, common - 70)
    val to     = math.min(math.max(x.length, y.length), common + 90)
    def window(s: String) = s"${if from > 0 then "…" else ""}${s.slice(from, to)}${if to < s.length then "…" else ""}"
    s"    common prefix: $common chars; first differs at char $common\n" +
    s"    $labelA=${window(x)}\n" +
    s"    $labelB=${window(y)}"
  }

  /** Films whose per-slot showtimes differ, by slot-key sizes. The screenings
   *  collection is keyed `filmId -> slotKey -> showtimes`. */
  def slots[K: Ordering](a: Map[K, Map[String, Seq[Showtime]]],
            b: Map[K, Map[String, Seq[Showtime]]],
            labelA: String = "0", labelB: String = "1"): String = {
    val films = (a.keySet ++ b.keySet).filter(f => a.get(f) != b.get(f))
    s"  ${films.size} film(s) differ; first: " + films.toList.sorted.take(3).map { f =>
      s"$f\n    $labelA=${a.getOrElse(f, Map.empty).view.mapValues(_.size).toMap}" +
      s"\n    $labelB=${b.getOrElse(f, Map.empty).view.mapValues(_.size).toMap}"
    }.mkString("\n  ")
  }
}
