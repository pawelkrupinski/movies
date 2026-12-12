package services.identity

import services.identity.measures.IdentityMeasures.*
import services.identity.measures.{FactRelations, Film, Measure, MeasuredListing, SourceReliability, StageRelays}

import Measure.Number

/** Who backs a film from a title group: the listing's venue, and whose claim its facts are — the venue's own, or the feed
 *  entry they were copied from (`SourceReliability.claimOf`) — kept as one string per group entry. A venue's own claim
 *  is the venue's name itself, no new string per listing for the corpus's life; a feed's is `venue` and `source` joined
 *  by [[Backer.Join]]. */
object Backer {
  val Join = '\u0001'
  /** Leads the key of a KEPT listing's entry ([[Listing.kept]]): it backs a film as any other does, but never toward
   *  overruling a present listing's feed link ([[VenueBacking.sources]]). */
  val Kept = '\u0002'
  def apply(venue: String, source: String): String = if (source == venue) venue else s"$venue$Join$source"
  /** `listing`'s entry: its venue and whose claim its facts are, marked when it is kept. */
  def of(listing: services.identity.measures.Listing): String = {
    val key = apply(listing.venue, SourceReliability.claimOf(listing))
    if (listing.kept) s"$Kept$key" else key
  }
  def kept(key: String): Boolean = key.nonEmpty && key.charAt(0) == Kept
  private def unmarked(key: String): String = if (kept(key)) key.substring(1) else key
  def venue(marked: String): String  = { val key = unmarked(marked); val at = key.indexOf(Join); if (at < 0) key else key.substring(0, at) }
  def source(marked: String): String = { val key = unmarked(marked); val at = key.indexOf(Join); if (at < 0) key else key.substring(at + 1) }
  /** Whose statement a backer's facts are for counting venues: the page a listings site serves every venue it lists
   *  ([[SourceReliability.claimOf]]'s "p:" claim), else its venue. */
  def origin(key: String): String = { val claim = source(key); if (claim.startsWith(SourceReliability.PageClaim)) claim else venue(key) }
}

/** The venues backing a film for every asker of the same title groups, each group's backing venues
 *  of a film found once: a wide release lists one title at thousands of venues over one candidate
 *  pool, and asking per member re-reads the whole group per member. A group no venue lists (an
 *  undecorated title nobody lists bare) backs nothing. One per resolve or calibration pass; not
 *  thread-safe. */
final class VenueBacking(groups: Map[String, Seq[(String, MeasuredListing)]]) {
  // By the record INSTANCE, not its value: hashing a whole record (every title, credit and
  // country) per lookup cost more than the backing it saved. An equal record held twice is only
  // computed twice, to the same venues.
  private val memo = scala.collection.mutable.HashMap.empty[String, java.util.IdentityHashMap[Film, Set[String]]]
  private def backing(titleGroups: Seq[String], f: Film): Iterator[String] =
    titleGroups.iterator.flatMap(group => memo.getOrElseUpdate(group, new java.util.IdentityHashMap[Film, Set[String]]())
      .computeIfAbsent(f, film => VenueBacking.backers(film, groups.getOrElse(group, Nil))))
  /** The venues of `titleGroups` (a listing's [[titleGroups]]) other than `ownVenue` backing `f` — the venues reading ONE
   *  listings site's entry page counted once ([[Backer.origin]]), and never when it is the listing's own page,
   *  `ownSource`: US Burns Court Sarasota's "NT Live: Hamlet" counted Film Streams Omaha's 2015 as a second venue's,
   *  both read off the one Flicks page that dated it so. A feed's catalogue id stays each venue's own listing of it. */
  def corroborating(titleGroups: Seq[String], f: Film, ownVenue: String, ownSource: String = "",
                    act: Authority.Act = Authority.Act.Corroborate): Int =
    countedBut(titleGroups, f, act, Read.Origin, ownVenue, ownSource)
  /** The SOURCES of `titleGroups` other than `ownSource` backing `f` ([[Backer.source]]): a feed entry's facts, copied
   *  onto every venue it lists, are one claim, counted once — what a feed's own link is weighed against
   *  (`services.identity.FeedLink`). `act`: what they are counted for, each entry only where its provenance may
   *  ([[Authority]]: a kept listing's entry never toward an overrule) -- whether the
   *  present sources overrule a present listing's link is theirs to say. */
  def sources(titleGroups: Seq[String], f: Film, ownSource: String, act: Authority.Act = Authority.Act.Corroborate): Int =
    countedBut(titleGroups, f, act, Read.Source, ownSource, ownSource)
  /** The director credits of the SOURCES of `titleGroups` other than `ownSource` whose own facts back `f`, each naming
   *  one of its directors EXACTLY — the same words in any order ([[services.titles.PersonKey]]), no spelling's slip: what
   *  a single source must state for a newer film to overrule a feed's link to an older namesake (`FeedLinkOverrule`).
   *  Asked only of a rival one source backs against such a link, so read straight off the groups. */
  def exactDirectorCredits(titleGroups: Seq[String], f: Film, ownSource: String, act: Authority.Act): Seq[String] =
    f.directorCredits.fold(Seq.empty[String]) { credits =>
      titleGroups.distinct.flatMap(groups.getOrElse(_, Nil)).collect {
        case (backer, l) if Authority.counts(backer, act) && Backer.source(backer) != ownSource && VenueBacking.backsFilm(l, f) =>
          l.directorCredits.names.filter(name => credits.keys(services.titles.PersonKey.of(name)))
      }.flatten.distinct
    }

  private enum Read { case Origin, Source }
  // Each group's backers of a film counted for `act`, read as origins or sources, once per group, film and act: every
  // listing scored against the film asked it again, each backer filtered and cut into its origin per call, and a
  // family's kept spellings make every group longer and every pool wider (VenueBacking.corroborating 129 -> 403 JFR
  // samples of a DE resolve with 61k kept, 2026-11-07).
  private val read = scala.collection.mutable.HashMap.empty[(String, Authority.Act, Read), java.util.IdentityHashMap[Film, Set[String]]]
  private def readOf(group: String, f: Film, act: Authority.Act, as: Read): Set[String] =
    read.getOrElseUpdate((group, act, as), new java.util.IdentityHashMap[Film, Set[String]]()).computeIfAbsent(f, film => {
      reads += 1
      backing(Seq(group), film).filter(Authority.counts(_, act)).map(if (as == Read.Origin) Backer.origin else Backer.source).toSet
    })
  private var reads = 0
  /** How many (group, film, act, reading) backings were read: the cost the counts are paid, whoever asks how often. */
  private[identity] def backingsRead: Int = reads
  /** How many of what `titleGroups` read as `as` back `f`, `but` and `besides` not counted. */
  private def countedBut(titleGroups: Seq[String], f: Film, act: Authority.Act, as: Read, but: String, besides: String): Int = {
    val sets = titleGroups.iterator.map(readOf(_, f, act, as)).filter(_.nonEmpty).toSeq
    val all  = sets match {
      case Seq(only) => only
      case _         => sets.foldLeft(Set.empty[String])(_ ++ _)
    }
    all.size - (if (all(but)) 1 else 0) - (if (besides != but && all(besides)) 1 else 0)
  }
}

object VenueBacking {
  /** Every [[Backer]] of `group` (the listings sharing the listing's title key) whose OWN facts back `f` — a title
   *  naming it, and its exact year or a credit of its director. */
  private def backers(f: Film, group: Seq[(String, MeasuredListing)]): Set[String] = {
    // A node's venues share one listing: its answer is found once, not once per venue.
    val backs = new java.util.IdentityHashMap[MeasuredListing, java.lang.Boolean]()
    group.iterator.filter { case (_, l) => backs.computeIfAbsent(l, listing => Boolean.box(backsFilm(listing, f))) }.map(_._1).toSet
  }
  /** Do the listing's own facts back `f`? The venue's title must NAME the film: a year or a director
   *  alone backs every film of that year or that director, and the walk of a director's filmography
   *  turns up all of them. Nor may another fact it publishes rule the film out ([[factsRuleOut]]). */
  private def backsFilm(l: MeasuredListing, f: Film): Boolean =
    namesFilm(l, f) && (
      l.statedYear.exists(y => f.year.contains(y)) ||
        creditsItsDirector(l, f)) && !factsRuleOut(l, f)

  /** Does a fact the listing publishes beside the year it shares with `f` rule the film out: another person credited in
   *  the same script, sharing no name's stem ([[FactRelations.otherPeople]]: "Marc Donskoi" is "Mark Donskoy") — a credit
   *  in another script is no other person here ("Wong Kar Wai" is TMDB's 王家衛) — or a runtime
   *  [[RuntimeContradiction]] minutes or more off? A year is every film of that year's: DE kinoheld's "MIRA" [2026]
   *  {Marie Limkilde} [85′] backed Daniella Saba's 16-minute 2026 "Mira", which then stood beside Limkilde's film for
   *  every bare "Mira" as corroborated, its release veto lifted. Never the runtime of a stage house's relay billed
   *  under the record's own house ([[StageRelays.billsItsHouse]]): the venue bills the performance with its intervals, UK "Royal
   *  Ballet: La Bayadère" [2018] [170′] the house's 128-minute recording (555004), and ruled out, its two venues backed
   *  nothing and it fell below the cut. */
  private def factsRuleOut(l: MeasuredListing, f: Film): Boolean =
    f.directors.exists(credits => FactRelations.otherPerson(l.directors, credits) && FactRelations.otherPeople(l.directors, credits)) ||
      (runtimeDelta(l, f, None) match {
        case Number(off) => math.abs(off) >= RuntimeContradiction && !(l.billsAStageHouse && StageRelays.billsItsHouse(l, f))
        case _           => false
      })
}
