package services.identity.measures

import services.titles.TitleContainment

import IdentityMeasures.*

/** The WORK a title names: its title before a subtitle, and the works two titles share or bill.
 *  Part of [[IdentityMeasures]], which exports it. Each side's works are read off its titles once
 *  ([[ListingWorks]], [[FilmWorks]]): the measures below weigh every listing against every film of
 *  its family's pool, and re-reading a film's dozens of titles per pair was a resolve's hot path. */
private[identity] object WorkMeasures {
  /** The WORK a title's subtitle hangs off: what stands before its first dash ("Cirque du Soleil:
   *  Kurios" of "Cirque du Soleil: Kurios - Gabinet osobliwości"), when a subtitle follows it. */
  private val SubtitleDash = """\s+[-–—]\s+""".r
  private def workOf(t: String): Option[String] =
    SubtitleDash.findFirstMatchIn(t).map(m => t.substring(0, m.start).trim).filter(w => TitleContainment.tokens(w).sizeIs >= 2)

  private val WorkSubtitle = """\s*[,:]\s+|\s+[-–—]\s+""".r
  private def leadingWork(t: String): Option[String] = WorkSubtitle.findFirstMatchIn(t).map(m => t.substring(0, m.start).trim)

  /** A listing's titles as the work measures read them, keyed: its own titles' and its original's ([[titleIsWorkOf]]),
   *  their works before a first comma, colon or dash ([[billsWorkOf]]), the own titles a dash parts in two distinct
   *  pieces, keyed ([[billsWorksOfTwoTitles]]), and the works before a subtitle dash ([[sharesWork]]). */
  final case class ListingWorks(ownKeys: Set[String], originalKeys: Set[String], leadingKeys: Set[String],
                                dashPairs: Seq[(String, String)], subtitledKeys: Seq[String])
  object ListingWorks {
    def of(ownTitles: Seq[String], originalTitle: Option[String]): ListingWorks =
      ListingWorks(keySet(ownTitles), keySet(originalTitle.toSeq), keySet(ownTitles.flatMap(leadingWork)),
        ownTitles.flatMap(own => dashPair(SubtitleDash.split(own).toSeq.map(key))), ownTitles.flatMap(workOf).map(key))
    private def keySet(titles: Seq[String]): Set[String] = titles.map(key).filter(_.nonEmpty).toSet
    /** A title's two pieces a dash parts, keyed, when it has exactly two and they differ. A piece of no word keys empty and
     *  names no film's work (a work is two words at least, [[workOf]]). */
    private def dashPair(pieces: Seq[String]): Option[(String, String)] = pieces match {
      case Seq(first, second) if first != second => Some((first, second))
      case _                                      => None
    }
  }

  /** A film's titles as the work measures read them: its titles' works before a subtitle dash, keyed
   *  ([[billsWorksOfTwoTitles]]); its own titles' ([[sharesWork]]); and its own titles' works before a first comma, colon
   *  or dash, keyed beside their word count ([[workNamedBy]]). */
  final case class FilmWorks(subtitledKeys: Set[String], ownSubtitledKeys: Set[String], leading: Seq[(String, Int)]) {
    /** Are `first` and `second`, two different works (a [[ListingWorks]] dash pair's), the works of two of the film's
     *  titles? Two different keys are two titles' works whenever the film names both. */
    def worksOfTwoTitles(first: String, second: String): Boolean = subtitledKeys(first) && subtitledKeys(second)
  }
  object FilmWorks {
    def of(titles: Seq[String], ownTitles: Seq[String]): FilmWorks =
      FilmWorks(titles.flatMap(workOf).map(key).toSet, ownTitles.flatMap(workOf).map(key).toSet,
        ownTitles.flatMap(leadingWork).map(work => key(work) -> TitleContainment.tokens(work).size))
  }

  /** Is the listing's whole title the film's WORK — its title before a subtitle, after a dash, a comma
   *  or a colon ("Leonas" of "Leonas, el instinto más salvaje", "BTS WORLD TOUR 'ARIRANG' IN BUENOS
   *  AIRES" of "…: Live Viewing")? The words of the work, or None. */
  def titleIsWorkOf(l: MeasuredListing, f: Film): Option[Int] = workNamedBy(l.titleWorks.ownKeys, f)
  /** Is the original title the venue publishes the film's WORK, as [[titleIsWorkOf]] — DE "Ein Hund namens Quill",
   *  published as "Quill", of "Quill - Ein Freund für´s Leben"? */
  def originalTitleIsWorkOf(l: MeasuredListing, f: Film): Option[Int] = workNamedBy(l.titleWorks.originalKeys, f)
  /** The words of the film's work (its title or original title before a subtitle) when one of the keys `own` is it. */
  private def workNamedBy(own: Set[String], f: Film): Option[Int] =
    f.titleWorks.leading.collectFirst { case (work, words) if own(work) => words }

  /** Does the listing's title name the film by the WORKS of two of its titles, one piece each — its two pieces a dash
   *  parts, each what one title of the film stands before its subtitle ([[workOf]])? DE Kamino's "Ecrire la vie - Writing
   *  Life" bills the French "Écrire la vie - Annie Ernaux racontée par des lycéennes et des lycéens" by its own work and
   *  its English title's ("Writing Life – Annie Ernaux Through the Eyes of High School Students"): two languages' names
   *  of one film, each a whole piece, as a [[containment]] `segment` names it — not a `fragment` of either title, which
   *  left the film denied and the Danish "Giv os en chance", TMDB's English "Writing life", taken by one piece. */
  def billsWorksOfTwoTitles(l: MeasuredListing, f: Film): Boolean =
    l.titleWorks.dashPairs.exists((first, second) => f.titleWorks.worksOfTwoTitles(first, second))

  /** Do the listing and the film bill the same WORK, each under its own subtitle — the title before a
   *  first comma, colon or dash ("BTS World Tour 'ARIRANG' In Buenos Aires: Live" and "…: Live
   *  Viewing")? The words of the work, or None. */
  def billsWorkOf(l: MeasuredListing, f: Film): Option[Int] = workNamedBy(l.titleWorks.leadingKeys, f)

  /** Do the listing and the film bill the same work under different subtitles — a venue's translated
   *  subtitle ("Gabinet osobliwości" for "Cabinet des curiosités")? */
  def sharesWork(l: MeasuredListing, f: Film): Boolean = l.titleWorks.subtitledKeys.exists(f.titleWorks.ownSubtitledKeys)
}
