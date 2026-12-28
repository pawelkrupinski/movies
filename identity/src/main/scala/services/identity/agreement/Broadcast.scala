package services.identity.agreement

import models.TmdbId
import services.identity.measures.{FactRelations, Film, IdentityMeasures, MeasuredListing, StageRelays, StageWorkId}
import services.identity.measures.{Listing, ListingShape}
import services.identity.vocabulary.{Answer, ScreeningDays}
import services.titles.billing.{BillingPieces, DecorationWords}

/**
 * The BROADCAST DATE JOIN: a stage relay airs on its house's published dates — the Met's "Samson et Dalila" live on
 * 5 December 2026 — and TMDB dates each production's record by its broadcast. A cluster billing a stage work
 * ([[StageRelays.stageWorksBilled]]) whose venues screen it on the very day one record of that work was
 * broadcast is that production, whatever its title leaves out: PL "Samson i Dalila" names neither the house nor the
 * season, yet on 5 December 2026 it can only be the Met's. A strong prior, not the only date: an encore or a delayed
 * retransmission airs within [[EncoreDays]] after it, which a title BILLING the record's house or season still names.
 *
 * Read over the films the cluster's own evidence reaches, none of them denied, on the agreement's way to the
 * projection — the days a venue screens on are no fact the venue-free model reads ([[Listing.screenings]]).
 */
object Broadcast {

  /** How long after its live broadcast a production's encores and retransmissions run. */
  val EncoreDays = 60

  /** A record the cluster's screenings take, and why. */
  final case class Taken(film: TmdbId, line: String)

  /** Whether one of `listings` states a day it screens on: a cluster stating none names no broadcast ([[take]]). */
  def onScreeningDays(listings: Seq[Listing]): Boolean = listings.exists(!_.screenings.isEmpty)

  /** The one record the cluster's screenings name: broadcast on one of the days the cluster screens on, else — a listing
   *  of the cluster billing the record's house or its season — the one broadcast within [[EncoreDays]] before one. Every record
   *  must bill a stage work each listing bills, and no fact a listing states may stand against it: its year, its
   *  director, its season, or a banner spelling another house — unless one of `productions` (film databases' records of
   *  the house's productions) credits the record's production with the director the listing credits. `Right(None)`: no
   *  such record, or two.
   *
   *  `Left`, the take WAITING, where a record it would weigh but for its day — every listing's billing fits it, and it
   *  states no release day — has a day not known yet (`undated`: a stored record filed when records kept only TMDB's
   *  year): those records, since any one might be the production broadcast on the cluster's day. A cluster one of whose
   *  listings' days could not be read ([[ScreeningDays.Unknown]]) waits too, asking no record: `Left` none; and so does
   *  one whose `productions` are not all answered.
   *
   *  The ONE broadcast join: the stage's take, a correction's switch and the unified fill's `broadcast.take` signal all
   *  read it; a reader that cannot wait reads a `Left` as no take. */
  def take(listings: Seq[Listing], measured: Listing => MeasuredListing, records: Seq[(TmdbId, Film)],
           productions: () => Answer[Seq[Film]] = () => Answer.Known(Nil))(
      undated: TmdbId => Boolean = _ => false): Either[Seq[TmdbId], Option[Taken]] =
    if listings.exists(_.screenings.isUnknown) then Left(Nil)
    else billed(listings, measured).fold[Either[Seq[TmdbId], Option[Taken]]](Right(None)) { (days, billing) =>
      credited(billing, records, productions).failedAs(Nil) match {
        case Answer.Unknown | Answer.Failed => Left(Nil) // failedAs leaves no Failed
        case Answer.Known(credited) => waitingOn(billing, records, credited, undated).toLeft(chosen(days, billing, records, credited))
      }
    }

  /** The records `take` waits on, if any: those every listing's billing fits but for a day ([[take]]'s `undated`). */
  private def waitingOn(billing: Seq[Billing], records: Seq[(TmdbId, Film)], credited: Seq[Film], undated: TmdbId => Boolean): Option[Seq[TmdbId]] =
    Some(records.collect { case (id, film) if film.released.isEmpty && billing.forall(_.fits(film, credited)) && undated(id) => id }.distinct)
      .filter(_.nonEmpty)

  /** The films databases' productions, read only for a record every listing's `billing` fits but by its banner. */
  private def credited(billing: Seq[Billing], records: Seq[(TmdbId, Film)], productions: () => Answer[Seq[Film]]): Answer[Seq[Film]] =
    if !records.exists { case (_, film) => billing.forall(_.fitsButTheHouse(film)) && !billing.forall(_.fits(film, Nil)) } then
      Answer.Known(Nil) else productions()

  /** How long a relay's encores run after TMDB dates its broadcast. */
  val RelayRunDays = 365

  /** Why a relay's take is not the production its venues screen, if it is not. All of these must hold:
   *  - every listing is a house's RELAY of the record: it bills a house ([[ListingShape.billsAHouse]]) and puts a banner on
   *    the work the record also bills under one ([[StageRelays.billing]]: "NT Live: Hamlet", "National Theatre
   *    Live: Hamlet") — not a film whose own title holds a house's word (US "Stage Fright", Hitchcock's 1950 film);
   *  - nothing the venue states itself ties it to the record: no title dates the record's year, and no listing whose
   *    facts are its own, not a listings site's catalogue entry ([[ListingShape.venueStated]]: not Flicks' film
   *    page, which links a new relay to an old production's page), states the record's year or director;
   *  - TMDB dates the record's broadcast more than [[RelayRunDays]] before the first screening, and a later record carrying
   *    the very same title within that run before it.
   *
   *  Measured on prod 2026-10-06 (every relay take of the five countries): it withdraws US "NT Live: All My Sons" at
   *  Oriental Theatre Milwaukee (Milwaukee Film bills the 2026 van Hove broadcast; Flicks links its 2019 page) and US
   *  "NT Live: Hamlet" (Burns Court bills the 2026 Abeysekera broadcast; Flicks links Cumberbatch's 2015 page), and
   *  keeps "Stage Fright" (Camelot Theatres' Hitchcock retrospective) and "Phantom of the Opera (1943)". `measured`:
   *  the listing as the model reads it; `others`: the other records the cluster's titles find, read only once the rest
   *  holds. */
  def superseded(listings: Seq[Listing], measured: Listing => MeasuredListing, taken: Film,
                 others: => Seq[(TmdbId, Film)]): Option[String] = {
    val days = listings.map(_.screenings).foldLeft(ScreeningDays.None)(_ ++ _)
    val run  = (day: java.time.LocalDate) => day.minusDays(RelayRunDays.toLong)
    def tiedToTaken(listing: Listing) =
      IdentityMeasures.titleYearOf(Seq(listing.title, listing.rawTitle).distinct).exists(taken.year.contains) ||
        ListingShape.venueStated(listing) && (listing.year.exists(taken.year.contains) || FactRelations.samePerson(listing.directors, taken.directors.getOrElse(Nil)))
    for
      first <- days.first
      last  <- days.lastDay
      aired <- taken.released.filter(_.isBefore(run(first)))
      if listings.forall(listing => ListingShape.billsAHouse(listing) && StageRelays.billing(measured(listing), taken).isDefined &&
        !tiedToTaken(listing))
      (newerOn, newer) <- newerOf(others, taken, aired, run(first), last)
    yield s"it screens from $first, over a year after its record was broadcast ($aired), and ${newer.titled} was broadcast $newerOn"
  }

  /** The latest of `others` carrying `taken`'s very title, broadcast after it (`aired`) within the relay's run (`from`,
   *  `to`), with its broadcast day. */
  private def newerOf(others: Seq[(TmdbId, Film)], taken: Film, aired: java.time.LocalDate, from: java.time.LocalDate,
                      to: java.time.LocalDate): Option[(java.time.LocalDate, Film)] =
    others.filter { case (_, film) => IdentityMeasures.key(film.title) == IdentityMeasures.key(taken.title) }
      .flatMap { case (id, film) =>
        film.released.filter(day => day.isAfter(aired) && !day.isBefore(from) && !day.isAfter(to)).map(day => (day, id, film))
      }.sortBy { case (day, id, _) => (day.toEpochDay, id) }.lastOption.map { case (day, _, film) => (day, film) }

  /** The `records` dated and fitting every listing's `billing` (with the `productions` credited), each with its broadcast day,
   *  one broadcast its film database holds twice counted once: the one every listing of it takes (UK Flicks' "Royal
   *  Opera House: Carmen", 1151422 and 1702759). */
  private def fittingOf(billing: Seq[Billing], records: Seq[(TmdbId, Film)], productions: Seq[Film]): Seq[(TmdbId, Film, java.time.LocalDate)] = {
    val fits = records.flatMap { case (id, film) =>
      film.released.filter(_ => billing.forall(_.fits(film, productions))).map((id, film, _))
    }.distinctBy(_._1)
    fits.filterNot { case (id, film, _) => fits.exists { case (other, record, _) => other != id &&
      StageRelays.sameBroadcast(film, record) && Ordering[(Int, Int, TmdbId)].lt(StageRelays.broadcastRecordOrder(other, record),
        StageRelays.broadcastRecordOrder(id, film)) } }
  }

  private def chosen(days: ScreeningDays, billing: Seq[Billing], records: Seq[(TmdbId, Film)], productions: Seq[Film]): Option[Taken] = {
    // one broadcast its film database holds twice is one record, the one every listing of it takes: the cluster's listings
    // may each reach one of them (UK Flicks' "Royal Opera House: Carmen", 1151422 and 1702759)
    val fitting = fittingOf(billing, records, productions)
    val onDay   = fitting.filter { case (_, _, aired) => days.contains(aired) }
    def encore(aired: java.time.LocalDate) = days.days.exists(day => !day.isBefore(aired) && !day.isAfter(aired.plusDays(EncoreDays)))
    val chosen = onDay match {
      case Seq(one) => Some(one -> "on the day")
      case Seq()    => Option.when(billing.exists(_.marked))(fitting.filter { case (_, _, aired) => encore(aired) }).collect { case Seq(one) => one -> "after the day" }
      case _        => None
    }
    chosen.map { case ((id, film, aired), when) => Taken(id, s"screens $when ${film.titled} was broadcast, $aired") }
  }

  /** Does a title bill a house's production: a stage work, and a banner beside it ("The Metropolitan Opera: Macbeth")? */
  def billsAProduction(title: String): Boolean =
    StageRelays.stageWorksBilled(Seq(title)).nonEmpty && Billing.bannerOf(Seq(title), StageRelays.billedIn(_, seasonNamed = false, housed = true).nonEmpty).nonEmpty

  /** The days the cluster screens on and what each of its listings bills — `None` when it screens on none. A listing billing
   *  no stage work fits no record ([[Billing.fitsButTheHouse]]), so such a cluster takes none and waits on none. */
  private def billed(listings: Seq[Listing], measured: Listing => MeasuredListing): Option[(ScreeningDays, Seq[Billing])] = {
    val days = listings.map(_.screenings).foldLeft(ScreeningDays.None)(_ ++ _)
    Option.when(!days.isEmpty) {
      val own      = listings.map(listing => Billing.of(listing, measured(listing)))
      // a listing crediting nobody is credited as its cluster's listings credit the production: the model joined it to them
      val credited = own.flatMap(_.listing.directors).distinct
      days -> own.map(b => if b.listing.directors.isEmpty then b.copy(credited = credited) else b)
    }
  }

  /** What one listing bills: the stage works its title names, its season, and its BANNER — the words of its pieces naming
   *  no work, four letters or more, no number or event word ("live", "retransmisja") among them. */
  private final case class Billing(works: Set[StageWorkId], season: Option[Int], banner: Set[String], listing: MeasuredListing,
                                    stated: MeasuredListing, credited: Seq[String]) {
    /** Does the listing name the production of a record: a record of one of its works, its season, a year and a director
     *  its facts do not deny, and a house its banner spells — or, its banner spelling another, a production of the
     *  record's house that one of `productions` (film databases' records) credits with the director the listing credits
     *  ([[credits]])? */
    def fits(film: Film, productions: Seq[Film]): Boolean =
      fitsButTheHouse(film) && (banner.isEmpty || Billing.spells(banner, Billing.bannerOf(film.titles, _ => false)) || credits(film, productions))

    /** [[fits]] on every count but the house the banner spells. */
    def fitsButTheHouse(film: Film): Boolean =
      StageRelays.stageWorks(film).exists(works) &&
        season.forall(own => film.season.forall(_ == own)) &&
        !FactRelations.yearsApart(stated.statedYear, film.year) && !FactRelations.otherPerson(stated.directors, film.directors.getOrElse(Nil))

    /** Does a film database credit the record's production with the director the listing credits: one of `productions`
     *  billing the record's house (its banner spelling the record's) and one of the works both bill, within a year of
     *  it where both are dated, and crediting the listing's director? The venue's own credit names the production where
     *  its banner names another house: UK Flicks' "RBO Cinema Season 2026-27: La Fanciulla Del West" credits Richard
     *  Jones, who staged the Met's — IMDb's and RT's records of it say so, TMDB's credits nobody. A listing crediting
     *  nobody reads its cluster's credit (`credited`: Lighthouse Poole's "RBO: Macbeth - Cert TBC" beside Flicks' RBO
     *  billing crediting Louisa Proske); one whose cluster credits nobody ("Opéra National de Paris: La fanciulla del
     *  West") is never one. */
    def credits(film: Film, productions: Seq[Film]): Boolean = credited.nonEmpty && {
      val house = Billing.bannerOf(film.titles, _ => false)
      val work  = StageRelays.stageWorks(film).intersect(works)
      house.nonEmpty && productions.exists { production =>
        FactRelations.samePerson(credited, production.directors.getOrElse(Nil)) &&
          StageRelays.stageWorks(production).exists(work) &&
          !FactRelations.yearsApart(production.year, film.year) &&
          { val own = Billing.bannerOf(production.titles, _ => false); own.nonEmpty && Billing.spells(own, house) }
      }
    }
    /** Does the title mark itself a relay of a house or a season — what an encore after the broadcast day needs? */
    def marked: Boolean = banner.nonEmpty || season.isDefined
  }

  private object Billing {
    /** Where a lower-case letter runs into an upper-case one: the seam of a camel-cased word. */
    private val CamelCase = """(?<=\p{Ll})(?=\p{Lu})""".r

    /** `measured`'s facts are what a record's year and director are read against — but a listings site's catalogue entry
     *  linked as the listing's page ([[ListingShape.venueStated]]: Flicks links an encore to an old season's page) states
     *  the catalogue's claim, not the venue's: then only the listing's own facts are. */
    def of(listing: Listing, measured: MeasuredListing): Billing = {
      val titles = Seq(listing.title, listing.rawTitle).distinct.map(tagApart)
      val named  = measured.seasonYear.isDefined
      val stated = if ListingShape.venueStated(listing) then measured else services.identity.measures.Evidence.of(listing, None).measured
      Billing(if named then StageRelays.stageWorksBilledInSeason(titles) else StageRelays.stageWorksBilled(titles), measured.seasonYear, bannerOf(titles, StageRelays.billedIn(_, named, housed = true).nonEmpty), measured,
        stated, measured.directors)
    }

    /** A title's trailing bracketed tag set apart as a piece of its own: UK "RBO: MACBETH (MET)" bills "Macbeth" beside the
     *  house's tag as "Macbeth - Met Opera" does, where run into one piece with the work the tag hid it. */
    private val TrailingTag = """\s*\(([^()]+)\)\s*$""".r
    private def tagApart(title: String): String =
      TrailingTag.replaceAllIn(title, tag => java.util.regex.Matcher.quoteReplacement(s" | ${tag.group(1)}"))

    /** The words of the titles' pieces that bill no stage work (`billsWork`, else the work a whole piece names), a word
     *  run together in camel case read as its parts: UK Flicks' "MetOpera" is the Met's "Opera". */
    def bannerOf(titles: Seq[String], billsWork: String => Boolean): Set[String] =
      titles.flatMap(BillingPieces.pieces)
        .filterNot(piece => billsWork(piece) || services.identity.measures.StageWorks.resolver.named(IdentityMeasures.key(piece)).nonEmpty)
        .flatMap(piece => services.titles.TitleContainment.tokens(CamelCase.replaceAllIn(piece, " ")))
        .filter(word => word.length >= 4 && !word.forall(_.isDigit) && !DecorationWords.EventWords(word)).toSet

    /** Does a listing's banner spell the record's house: every word of it the house's (an abbreviation: "Opera" of "The
     *  Metropolitan Opera"), or two of them at least ("Royal Ballet" of "Royal Ballet & Opera")? One shared word is a
     *  coincidence of vocabulary — the Paris Opera's banner shares only "opera" with the Met's. */
    def spells(banner: Set[String], house: Set[String]): Boolean = banner.subsetOf(house) || (banner intersect house).sizeIs >= 2
  }
}
