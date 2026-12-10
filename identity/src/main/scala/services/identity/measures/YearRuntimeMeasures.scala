package services.identity.measures

import java.util.Locale

import models.EmbeddedYear
import services.titles.billing.DecorationWords
import services.titles.{TitleContainment, TitleSeason}

import IdentityMeasures.*
import Measure.{Category, Missing, Number}

/** The facts a listing states against a film's: its countries, its year and runtime deltas, and the year its titles write.
 *  Part of [[IdentityMeasures]], which exports it. */
private[identity] object YearRuntimeMeasures {
  /** Minutes a venue's running time may stand off the film's and still corroborate it: trailers and rounding. */
  val RuntimeBand = 10
  /** ISO 3166-1 alpha-2 code of a country as a venue spells it, read from the JDK's own
   *  country names in the deployment languages and its alpha-2/alpha-3 codes. No curated table:
   *  a spelling the JDK does not know is unmapped. */
  private lazy val isoByName: Map[String, String] = {
    val languages = Seq("pl", "en", "de", "es", "fr", "it").map(Locale.forLanguageTag)
    Locale.getISOCountries.iterator.flatMap { iso =>
      val l = Locale.of("", iso)
      (languages.map(l.getDisplayCountry) ++ Seq(iso) ++ alpha3(l))
        .map(key).filter(_.nonEmpty).map(_ -> iso)
    }.toMap
  }

  /** A country's alpha-3 code; one with none (the JDK throws MissingResourceException) simply has no such spelling. */
  private def alpha3(country: Locale): Option[String] =
    try Some(country.getISO3Country) catch { case _: java.util.MissingResourceException => None }

  /** The ISO code of a country as a venue spells it: the JDK's table, else a dissolved state's code under one of the
   *  spellings [[CountryLineage]] names ("Czechoslovakia" → XC, TMDB's own code for it). */
  def countryCode(name: String): Option[String] = {
    val k = key(name)
    isoCountryOfKey(k).orElse(CountryLineage.codeOfKey(k))
  }

  /** The ISO code of a country spelling already turned into a comparison key — what a frozen
   *  measure (`PinnedGateMeasures`) looks a spelling up by under its own key function. */
  private[identity] def isoCountryOfKey(spellingKey: String): Option[String] = isoByName.get(spellingKey)

  /** How a listing's countries relate to the film's, the listing's read through `code`: a match when they `share` one,
   *  by default a country or its dissolved predecessor or successor ([[CountryLineage.share]]: a venue's "Czechia"
   *  against TMDB's XC). */
  def countryRelation(listing: Seq[String], film: Option[Seq[String]], code: String => Option[String] = countryCode,
                      share: (Set[String], Set[String]) => Boolean = CountryLineage.share): Measure = {
    val own = listing.flatMap(code).toSet
    if (listing.isEmpty) MissingListing
    else if (own.isEmpty) Missing("unmapped")
    else film.map(_.toSet) match {
      case None                => MissingFilm
      case Some(fc) if fc.isEmpty => MissingFilm
      case Some(fc)            => Category(if (share(own, fc)) "match" else "mismatch")
    }
  }

  private[identity] def delta(a: Option[Int], b: Option[Int]): Measure = (a, b) match {
    case (None, _)          => MissingListing
    case (_, None)          => MissingFilm
    case (Some(x), Some(y)) => Number((x - y).toDouble)
  }

  /** The film's year minus a year the listing's title carries. */
  private[identity] def filmMinus(film: Option[Int], listing: Option[Int]): Measure = (listing, film) match {
    case (None, _)          => MissingListing
    case (_, None)          => MissingFilm
    case (Some(l), Some(f)) => Number((f - l).toDouble)
  }

  /** The listing's `runtime.delta` against the film, SIGNED: its stated runtime less the CLOSEST (by size of the gap) of
   *  the runtimes TMDB states for the film in any language it was fetched in ([[Film.runtimes]]) and of the cuts
   *  [[FilmCuts]] names — a listing running as any translation's cut runs as the film. Positive when the venue bills more
   *  minutes (an interval, an introduction, a short before the feature), negative when it bills fewer (another cut,
   *  another film); a gap the same size either way reads as the longer billing. Its table is fitted on each side of 0
   *  ([[EvidenceDirection.Peaked]]); the hand-written rules read its size ([[runtimeGap]]). A listing billing an EDITION ([[DecorationWords.billsAnEdition]]: "… (Extended Edition)",
   *  "Director's Cut", "Redux") that runs LONGER than every one of them states nothing for or against it: TMDB keeps no
   *  record of an extended cut apart from its film's ("The Return of the King" is 201 minutes in every language, its
   *  extended edition 263), so the longer cut is neutral. A shorter one still counts: an edition never makes a film shorter.
   *  So is a slot LONGER than the film by more than [[RuntimeBand]] beside an event its billing joins
   *  ([[runsAnEvent]]: "It's Nice Up North + Q&A" at 120 minutes is the 80-minute film and its Q&A): the event's minutes
   *  are no fact about the film; and the record's own relay billed ([[relaysTheRecord]]): its interval's minutes are
   *  no fact about the record. Within the band it still agrees: ICA's 92-minute "… A Jason Molina Story + Q&A" is the
   *  91-minute film. */
  private[identity] def runtimeDelta(l: MeasuredListing, f: Film, country: Option[String], title: Category = Unrelated): Measure = l.statedRuntime match {
    case None => MissingListing
    case Some(stated) =>
      val longest = longestRuntime(f)
      if (longest == 0) MissingFilm
      else {
        val off = closestOff(stated, f)
        if (stated > longest && runsPastTheRecord(l, f, country, title, off)) MissingListing
        else Number(off.toDouble)
      }
  }
  /** Each runtime the record states ([[Film.runtime]], its [[Film.alternativeRuntimes]]) and each of its billed cuts'
   *  ([[FilmCuts]]: a billed cut runs as the film), the unknown (0) left out. Walked in place, not as a collection: every
   *  listing is measured against every candidate. */
  private def eachRuntime(f: Film)(visit: Int => Unit): Unit = {
    def known(runtime: Int): Unit = if (runtime > 0) visit(runtime)
    f.runtime.foreach(known)
    if (f.alternativeRuntimes.nonEmpty) f.alternativeRuntimes.foreach(known)
    FilmCuts.of(f.imdbNumber).foreach(cut => known(cut.runtime))
  }
  /** The longest of the record's runtimes ([[eachRuntime]]), 0 when it states none. */
  private def longestRuntime(f: Film): Int = {
    var longest = 0
    eachRuntime(f)(runtime => longest = math.max(longest, runtime))
    longest
  }
  /** The stated runtime less the record's runtime closest to it ([[eachRuntime]], [[closerRuntime]]). */
  private def closestOff(stated: Int, f: Film): Int = {
    var off = Int.MaxValue
    eachRuntime(f) { runtime =>
      val d = stated - runtime
      if (closerRuntime(d, off)) off = d
    }
    off
  }
  /** Is a runtime `d` minutes off the stated one closer to it than the closest yet (`off`): fewer minutes off, or as many
   *  and the venue's longer? */
  private def closerRuntime(d: Int, off: Int): Boolean = math.abs(d) < math.abs(off) || (math.abs(d) == math.abs(off) && d > off)
  /** Of a listing billing longer than every runtime of the record, `off` minutes past the closest: is that no fact about
   *  the record — an edition it bills, or, past the band, an event it runs or the record's own relay? */
  private def runsPastTheRecord(l: MeasuredListing, f: Film, country: Option[String], title: Category, off: Int): Boolean =
    billsAnEdition(l, f, country) || (off > RuntimeBand && (runsAnEvent(l) || ((title ne Unrelated) && relaysTheRecord(l, f, title))))

  /** Two listings' stated runtimes apart ([[IdentityMeasures.listingListing]]) — absent when the one billing an event beside the film runs longer, past the band:
   *  the event's minutes, no fact about the film ([[runtimeDelta]]). */
  private[identity] def listingRuntimeDelta(a: MeasuredListing, b: MeasuredListing): Measure =
    (a.statedRuntime, b.statedRuntime) match {
      case (Some(x), Some(y)) if (x - y > RuntimeBand && runsAnEvent(a)) ||
                                 (y - x > RuntimeBand && runsAnEvent(b)) => MissingListing
      case (x, y)                                                                       => absDelta(x, y)
    }

  /** The title relation a caller of [[runtimeDelta]] that read none passes: no relay of the record is then read (a value,
   *  not a by-name test: the measure runs for every listing against every candidate, and a thunk a call is its allocation). */
  private val Unrelated = Category("unrelated")

  /** Does the listing bill the record's own RELAY: a stage house's relay of the record's work under the record's own house
   *  ([[StageRelays.billsItsHouse]], no other work named: [[StageRelays.namesAnotherWork]]), or, its `title` naming the
   *  record ([[NamingRelations]]), a relay's banner ([[services.titles.RelayBanner]]: "NT Live", "Exhibition on Screen")
   *  that the record's title bills too? The
   *  venue bills the performance with its interval and introduction, which TMDB's record of the relay leaves out, or
   *  states only as a placeholder: UK Cineworld's, Everyman's and Showcase's "National Theatre Live: Hay Fever" [160′]
   *  ×134 beside the 120-minute record (1791571), whose 40 minutes kept their node under the cut and every bare spelling
   *  between it and the record's other venues apart. Only the screened season's record ([[recordsTheScreenedSeason]]); read
   *  only of a listing running longer than it. */
  private[identity] def relaysTheRecord(l: MeasuredListing, f: Film, title: Category): Boolean =
    recordsTheScreenedSeason(l, f) && (
      (l.billsAStageHouse && StageRelays.billsItsHouse(l, f) && !StageRelays.namesAnotherWork(l, f)) ||
        (NamingRelations(title.value) && services.titles.RelayBanner.billed(l.ownTitles) && services.titles.RelayBanner.billed(f.titles)))

  /** Is the record dated in the performing season the listing's screenings fall in, or the year it closes in: the
   *  season's own relay, not the house's earlier recording of the work, whose shorter running time still tells it apart
   *  (UK "Royal Ballet: La Bayadère" [170′], screening in 2026/27, is no 2018 recording of 128 minutes, 555004). */
  private def recordsTheScreenedSeason(l: MeasuredListing, f: Film): Boolean =
    l.dating.screeningsSeason.exists(season => f.year.exists(year => year == season || year == season + 1))

  /** Does the listing's billing join an event to its film ([[joinedEvents]]: "+ Q&A", "+ Recorded Q&A", "+ Interval"),
   *  whose minutes its running time may hold beside the film's? A second feature ("Panem-Mockingjay 1+2") is no event. */
  private[identity] def runsAnEvent(l: MeasuredListing): Boolean = joinedEvents(l).nonEmpty

  /** Does the listing bill an edition of the film: by its title ([[DecorationWords.billsAnEdition]]), or by its year, one
   *  TMDB dates a release of the film's edition in ([[Film.editionYear]]: Prince Charles's "Apocalypse Now", 2019, is
   *  its 2019 Final Cut)? */
  private def billsAnEdition(l: MeasuredListing, f: Film, country: Option[String]): Boolean =
    DecorationWords.editionBilled(l.editionWords, f.titleWords) || l.year.exists(f.editionYear(_, country))

  private[identity] def absDelta(a: Option[Int], b: Option[Int]): Measure = delta(a, b) match {
    case Number(d) => Number(math.abs(d))
    case other     => other
  }

  /** A year titles put in as a delimited annotation ("(2026)"), outside any season. */
  def titleYearOf(titles: Seq[String]): Option[Int] = {
    val seasonless = titles.map(withoutSeasons)
    EmbeddedYear.ofAll(seasonless ++ seasonless.flatMap(labelledYears), Int.MaxValue)
  }

  /** A bracket dating the title beside a name — a studio's, a label's: UK Windmill Littlehampton's "DRACULA (Hammer 1958) 4K
   *  Restoration - Directors Cut" is Fisher's 1958 film — as the bracketed year [[titleYearOf]] reads ("(1958)"). A month,
   *  or a word an edition, an event or a print is billed by — a compound of an event's word too — dates the screening, not
   *  the film: DE "Der Physiopath (März 2027)", "Krimizeit (Krimifestival 2026)", "(Re-release 2025)". */
  private def labelledYears(title: String): Iterator[String] =
    if (!TitleSeason.hasAsciiDigit(title)) Iterator.empty
    else LabelledYear.findAllMatchIn(title).filterNot(m => TitleContainment.tokens(m.group(1)).exists(datesAScreening))
      .map(m => s"(${m.group(2)})")
  private[identity] def datesAScreening(word: String): Boolean =
    DecorationWords.EditionWords(word) || DecorationWords.EventWords(word) || services.titles.FormatTags.FormatToken.contains(word) ||
      MonthNames(word) || DecorationWords.EventWords.exists(event => event.length >= 5 && word.length > event.length && word.contains(event))
  /** Every locale's month names, as title words. */
  private lazy val MonthNames: Set[String] =
    (for { locale <- java.util.Locale.getAvailableLocales.iterator; month <- java.time.Month.values.iterator
           style <- Iterator(java.time.format.TextStyle.FULL, java.time.format.TextStyle.FULL_STANDALONE) }
      yield TitleContainment.tokens(month.getDisplayName(style, locale))).flatten.filter(_.length >= 3).toSet
  private val LabelledYear = """[(\[]\s*(\p{L}[\p{L}'’.&-]*(?:\s+\p{L}[\p{L}'’.&-]*)?)\s+((?:18|19|20)\d{2})\s*[)\]]""".r
}
