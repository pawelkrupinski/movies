package services.identity.measures

import models.TmdbId
import services.titles.TitleContainment
import services.titles.billing.{BillJoins, BillingParse}

import IdentityMeasures.*
import Measure.Category

/** How a listing's titles name a film ([[titleRelation]]), its original title's relation, the pieces naming a film, and
 *  the titles venues publish for a film.
 *  Part of [[IdentityMeasures]], which exports it. */
private[identity] object TitleRelationMeasures {
  /** How the listing's title names the film: its localised title exactly, its original title,
   *  an alternative title, one whole banner segment, the film's title as a token run along one edge
   *  of the listing's (`decorated`: "Ken Russell's The Devils"), the listing's title as a run along
   *  one edge of the film's (`fragment`: "It" beside "It Ends with Us"), some shared words, or
   *  nothing. The two containments are opposite evidence — a decoration names the film, a fragment
   *  names a shorter, often different one — so they are measured apart.
   *
   *  A film record of the listing's season production ([[StageRelays.namesSeasonProduction]]) is a
   *  `segment`: the listing's work segment is the record's, under the same season. Only a FILM's
   *  record says so — two listings' banners do not tell one house from another (the Met's and the
   *  Royal Opera's "Carmen" of one season), so `listingListing` does not read it.
   *
   *  So is a record BILLING the listing's work under the listing's house ([[StageRelays.billing]]): the same
   *  banner once seasons and bracketed years are dropped ("The Metropolitan Opera: Manon (2027)"
   *  and "The Metropolitan Opera 2026/27: Manon"), one abbreviating the other ([[services.titles.StageHouse.abbreviates]]), or
   *  the house the listing's banner was learned to be (`houses`). The first two are the names
   *  alone, so two listings read them too: UK "NT LIVE: Golden Boy (15)" [180′] and "National
   *  Theatre Live: Golden Boy" [150′] measured an `overlap`, which with the half hour between them
   *  kept them apart by the learned cut, and "NT Live: Golden Boy" ×5 with them. */
  def titleRelation(l: MeasuredListing, f: Film, houses: BannerHouses = BannerHouses.Unknown, qualifiers: Qualifiers = Qualifiers.Unknown): Category =
    titleRelation(l, f, Some(houses), qualifiers)

  /** Does none of the listing's own titles or its original share a word with any of the film's titles — not even one a
   *  title runs together ("NTLive: Hayfever" of "National Theatre Live: Hay Fever"), a word of [[GluedWord]] letters at
   *  least found inside the other's key, nor one misspelt by a letter ("Grenzrerfahrungen" of "Grenzerfahrungen", a word
   *  of [[SpeltWord]] letters at least)? A title relation of `none`, read without the relation's pieces. */
  def sharesNoWord(l: MeasuredListing, f: Film): Boolean = {
    val own = l.ownForms ++ l.originalTitle.map(TitleForm(_))
    def misspelt(a: TitleForm, b: TitleForm) =
      a.words.exists(word => word.length >= SpeltWord && b.words.exists(other => tools.EditDistance.within(word, other, 1)))
    !own.exists(a => f.forms.exists(b => a.wordSet.exists(b.wordSet) || misspelt(a, b) ||
      a.words.exists(word => word.length >= GluedWord && b.key.contains(word)) || b.words.exists(word => word.length >= GluedWord && a.key.contains(word))))
  }
  private val GluedWord = 4
  private val SpeltWord = 5

  /** Do a venue of country `venue` and a film of country `film` (ISO-3166-1 codes) speak one language: the same country, or
   *  two this deployment serves in one language ([[models.Country.all]]: the United Kingdom and the United States)? */
  def sharesLanguage(venue: String, film: String): Boolean = venue == film || languageOf(venue).exists(languageOf(film).contains)
  /** The language (ISO 639-1) this deployment serves a country (ISO-3166-1) in, if it serves it. */
  def languageOf(country: String): Option[String] = models.Country.all.find(_.language.getCountry == country).map(_.language.getLanguage)

  /** `houses`: `None` for two listings, whose banners name no house on record.
   *
   *  A record title that is only one of the listing's [[Qualifiers]] names nothing: "Director's
   *  Cut" (2016) shares the words of "Dark City: Director's Cut" but is not its film, so it is
   *  measured on the record's other titles, and as an `overlap` when it has none. */
  private[identity] def titleRelation(l: MeasuredListing, f: Film, houses: Option[BannerHouses], qualifiers: Qualifiers): Category = {
    val ls  = l.ownForms
    val all = f.forms
    val own = l.ownKeys
    val (originalForms, alternativeForms) = all.drop(1).splitAt(f.originalTitle.size)
    if (namesTitle(ls, own, f.titleForm)) Category("exact")
    else if (namesOneOf(ls, own, originalForms)) Category("original")
    else if (namesOneOf(ls, own, alternativeForms)) Category("alternative")
    else containedIn(l, f, houses, qualifiers).getOrElse(
      if (ls.exists(a => all.exists(b => a.wordSet.exists(b.wordSet)))) Category("overlap") else Category("none"))
  }
  /** Does a listing's title (its forms `ls`, their keys `own`) name the film's own title form exactly: its key, its
   *  [[articleless]] or [[partSpelled]] spelling, a word a typo apart, its Latin, ampersand or sharp-s spelling? */
  private def namesTitle(ls: Seq[TitleForm], own: Set[String], titleForm: TitleForm): Boolean =
    own.contains(titleForm.key) || articleless(ls)(titleForm) || ls.exists(a => oneTypoApart(a.words, titleForm.words)) ||
      spelledAlike(ls, titleForm) || partSpelled(ls)(titleForm)
  /** Does a listing's title spell the film's title form alike: in Latin letters, with `&` for its "and", or with `ss` for
   *  its `ß`? */
  private def spelledAlike(ls: Seq[TitleForm], titleForm: TitleForm): Boolean =
    (titleForm.latinKey.nonEmpty && ls.exists(_.latinKey == titleForm.latinKey)) ||
      ls.exists(a => a.ampersand && a.spellingKey.nonEmpty && a.spellingKey == titleForm.spellingKey) ||
      titleForm.sharpS && ls.exists(a => a.sharpSKey.nonEmpty && a.sharpSKey == titleForm.sharpSKey)
  /** Does a listing's title name one of the film's `forms` (its original or its alternative titles): by key, or by its
   *  [[articleless]] or [[partSpelled]] spelling? */
  private def namesOneOf(ls: Seq[TitleForm], own: Set[String], forms: Seq[TitleForm]): Boolean =
    forms.map(_.key).exists(own) || forms.exists(articleless(ls)) || forms.exists(partSpelled(ls))
  /** The film's title with the part it numbers spelled otherwise: "Diuna: część 3" is "Diuna: Część trzecia" (PL Kino
   *  ODEON's billing measured an `overlap` of it, and was denied as another instalment). */
  private def partSpelled(ls: Seq[TitleForm])(t: TitleForm): Boolean = t.partKey.nonEmpty && ls.exists(_.partKey == t.partKey)
  /** The film's title with the leading article the venue dropped: "Brides of Dracula" is "The Brides of Dracula"
   *  (US Metrograph's listing took Fisher's "Dracula" over a `fragment` of its own film). Three words left at least —
   *  "Spookies" is no more "The Spookies" than any other — and never the other way: a listing's own article is its title's.
   *  A plain title, not a banner's: "Royal Ballet: Swan Lake" is not thereby "The Royal Ballet: Swan Lake" (2024), the
   *  house's earlier recording, over the 2026/27 broadcast its banner names. */
  private def articleless(ls: Seq[TitleForm])(t: TitleForm): Boolean =
    !t.text.contains(':') && t.afterArticle.exists(rest => rest.sizeIs >= 3 && ls.exists(a => !a.text.contains(':') && a.words == rest))
  /** How the listing's shapes contain the film's titles ([[containment]]) — those the listing's qualifiers leave
   *  ([[Qualifiers.of]]) — when no title names it whole: a segment also where the billing names a house's season
   *  production or bills works of two titles. None when the qualifiers leave no title. */
  private def containedIn(l: MeasuredListing, f: Film, houses: Option[BannerHouses], qualifiers: Qualifiers): Option[Category] = {
    val all = f.forms
    lazy val qualifying = qualifiers.of(l)
    val fs  = if (qualifiers.companions.isEmpty) all else all.filterNot(t => qualifying(t.yearless))
    if (fs.isEmpty) None
    else containment(l.ownForms, l.shapeKeys, fs,
      houses.isDefined && StageRelays.namesSeasonProduction(l, f) || StageRelays.billing(l, f).exists(houses.getOrElse(BannerHouses.Unknown).same) ||
        billsWorksOfTwoTitles(l, f), l.shapeWords, l.undecoratedWords)
  }

  /** How one side's titles name the other's once no whole title matches: a whole delimited piece
   *  of them (a banner segment, the title without a trailing bracket — `segment`, from `shapes`),
   *  the other's title as a token run along one edge of one of them (`decorated`: "Ken Russell's
   *  The Devils"), or one of them as a run along one edge of the other's (`fragment`: "It" beside
   *  "It Ends with Us"). `alsoSegment` is another reason to read a segment (the title relation's
   *  season production, or a billing naming the works of two of its titles), asked only when no shape matches. ONE definition for the title and the
   *  original-title relations. */
  private def containment(own: Seq[TitleForm], shapeKeys: Seq[String], others: Seq[TitleForm], alsoSegment: => Boolean = false,
                          shapeWords: Seq[Seq[String]] = Nil, undecorated: Seq[Seq[String]]): Option[Category] = {
    val otherKeys = others.map(_.key).filter(_.nonEmpty).toSet
    // a title closing on an author's credit is read without it: the author's name is no edge a film's title decorates
    val ow = own.map(_.creditedWords).filter(_.nonEmpty)
    val fw = others.map(_.words).filter(_.nonEmpty)
    // A shape one venue typo from the film's title is a segment too ("Pradhama Drishtiya Kuttakkar
    // (Malayalam)" of "Pradhama Drishtya Kuttakkar", `oneTypoApart`).
    if (shapeKeys.exists(otherKeys) || shapeWords.exists(sw => fw.exists(oneTypoApart(sw, _))) || alsoSegment) Some(Category("segment"))
    // The title with its learned banner stripped decorates the film too: "Horror Season 2026 Manhunter:
    // The Final Cut" leaves "Manhunter: The Final Cut", "Manhunter" and an edition label. Not any shape:
    // "Fanciulla Encore (2027)" without its year does not decorate a film called "Encore".
    else if ((ow ++ undecorated).exists(a => fw.exists(b => TitleContainment.isTokenRun(b, a)))) Some(Category("decorated"))
    else if (ow.exists(a => fw.exists(b => TitleContainment.isTokenRun(a, b)))) Some(Category("fragment"))
    else None
  }

  /** The pieces of the listing's title that NAME the film, as words: a title shape equal to one of
   *  the film's titles (the whole title, a banner segment), or one of the film's titles as a run
   *  along one edge of the listing's (a decoration). Empty when no piece names it. */
  def namingPieces(l: MeasuredListing, f: Film): Set[Seq[String]] = {
    // The record's and the listing's forms, each normalised once per instance: this runs for every
    // node against every candidate (`namesOnlyItsVenue`), a quarter of a resolve when it re-ran the regexes.
    val filmForms = f.forms.filter(_.key.nonEmpty)
    val keys      = filmForms.map(_.key).toSet
    val segments  = l.shapeKeys.zip(l.shapeWords).collect { case (shapeKey, shapeWords) if keys(shapeKey) => shapeWords }
    val edgeRuns  = for {
      own  <- l.ownForms.map(_.words)
      film <- filmForms.map(_.words) if TitleContainment.isTokenRun(film, own)
    } yield film
    (segments ++ edgeRuns).filter(_.nonEmpty).toSet
  }

  /** Does the listing name, after a relay's BANNER, another work than the film? Every own title with a banner ("X: Y")
   *  bills a relay's banner before its colon (`relayBanner`, the caller's [[services.titles.RelayBanner.billed]]:
   *  "Exhibition on Screen", "NT Live") and shares no
   *  word after it with any of the film's titles, and every title of the film names a word of 4+ letters the listing
   *  lacks -- the film names a work of its own, which the listing does not. A series' films share its director, running
   *  time and year: DE "Exhibition on Screen: Renoir und die Liebe" (Ali Ray, 90') is not her "Exhibition On Screen: Frida
   *  Kahlo". A title whose work sits BEFORE the colon names its film: PL "MUNCH: MIŁOŚĆ, DUCHY I WAMPIRZYCE" translates
   *  the subtitle of "Munch: Love, Ghosts & Lady Vampires", UK "Highlander: 40th Anniversary VHS Screening" carries the
   *  whole "Highlander", "Polar Express: Christmas Eve PJ Party" the whole "The Polar Express". */
  def namesAnotherWork(l: MeasuredListing, f: Film, relayBanner: String => Boolean): Boolean = {
    val billings  = l.ownTitles.distinct.flatMap(_.split(":", 2) match {
      case Array(banner, work) if work.trim.nonEmpty => Some(banner -> TitleForm(work))
      case _                                         => None
    })
    val filmWords = f.forms.flatMap(_.wordSet).toSet
    val ownWords  = l.ownForms.flatMap(_.wordSet).toSet
    billings.nonEmpty && billings.forall((banner, work) => relayBanner(banner) && (work.wordSet intersect filmWords).isEmpty) &&
      f.forms.forall(_.words.exists(word => word.length >= 4 && !ownWords(word)))
  }

  /** Does the listing's title name the two films by DISJOINT pieces — "Lalka (Dolly)" names
   *  Kawalski's "Lalka" by one word and Blackhurst's "Dolly" by the other, and neither by the
   *  whole? Then its title names both alike, and only what else it publishes can tell them apart.
   *  Two pieces are disjoint when they share no word, or when they sit at spans of the listing's
   *  title that do not overlap: the double bill "The Gruffalo + The Gruffalo's Child" names each
   *  film by its own part of the title, though both parts spell "The Gruffalo". Nested pieces are
   *  no such tie: "Joker: Folie à deux" names its own film by the whole title and "Joker" only by
   *  a piece of it, and a film whose own title joins two others' ("Romeo + Juliet") is named by
   *  the whole title, which every piece overlaps. */
  def namedApart(l: MeasuredListing, a: Film, b: Film): Boolean = {
    val (pa, pb) = (namingPieces(l, a), namingPieces(l, b))
    pa.nonEmpty && pb.nonEmpty && (
      pa.forall(x => pb.forall(y => (x.toSet intersect y.toSet).isEmpty)) ||
        l.ownTitles.map(words).distinct.exists(placedApart(pa.toSeq, pb.toSeq, _)))
  }
  /** Can every piece of `pa` and of `pb` be placed in `title` (one occurrence each) so that no word
   *  of the title is under a piece of both? Every piece must occur in it: "Tokyo Story (Tokyo
   *  Monogatari)" names Ozu's film by both of its titles, which leave "Tokyo" nowhere of its own. */
  private def placedApart(pa: Seq[Seq[String]], pb: Seq[Seq[String]], title: Seq[String]): Boolean = {
    def placements(pieces: Seq[Seq[String]]): Seq[Set[Int]] =
      pieces.foldLeft(Seq(Set.empty[Int])) { (covered, p) =>
        for { c <- covered; i <- title.indices if title.startsWith(p, i) } yield c ++ (i until i + p.size)
      }
    val (ca, cb) = (placements(pa), placements(pb))
    ca.exists(x => cb.exists(y => (x intersect y).isEmpty))
  }

  /** The titles VENUES publish for film records, beside the record's own: a listing whose original
   *  title names one record exactly publishes its own title as that record's title in its language
   *  — an alternative title the record may lack (TMDB titles André Rieu's 2026 Maastricht concert
   *  in English only; Multikino lists it as "Andre Rieu. Niech żyje Maastricht!", originally "Andre
   *  Rieu's 2026 Summer Concert: Viva Maastricht!"). Read so only when
   *  - every listing of the title that publishes a different original title publishes the same one:
   *    venues giving one title two originals ("La invitación" as "The Invitation" and "The Invite")
   *    name two films by it;
   *  - that original is the title or original title of exactly ONE of `films`: "Niebo nad
   *    Normandią", originally "Pressure", names one of nine "Pressure"s, and which one is the
   *    listing's facts' to tell, not a title the other eight gain; and
   *  - the title does not name the record already ([[NamingRelations]]): "Coraline (2009)",
   *    originally "Coraline", is a dated spelling of the record's title, not a translation; and
   *  - it is no stage relay of another stage work than the record's ([[StageRelays.namesAnotherStageWork]]): DE Cinefactory's
   *    "MET Opera: Macbeth 2026", its original title copied from last season's Onegin, is no title of "MET Opera: Eugen
   *    Onegin"; and
   *  - it numbers no other instalment than the record's ([[numeralRelation]] `different`): DE UFA Palast's "League of
   *    Legends Worlds 26 - Finals in Cinema", its original title copied from the 2025 final's "League of Legends
   *    Worlds25 - Finals in Cinema", is no title of that record.
   *  Keyed by film id, each title once (its smallest spelling), sorted: a function of the two sets. */
  def venueTitles(listings: Iterable[MeasuredListing], films: Iterable[(TmdbId, Film)]): Map[TmdbId, Seq[String]] = {
    val translated = translatedTitles(listings)
    val unanimous = translated.groupMap(_._1)(_._2).view.mapValues(_.distinct).collect { case (t, Seq(only)) => t -> only }.toMap
    val spelling  = translated.groupMapReduce(_._1)(_._3)((a, b) => if (a <= b) a else b)
    val filmsByKey = films.toSeq.flatMap { case (id, f) => f.ownTitleKeys.map(_ -> (id, f)) }
      .groupMap(_._1)(_._2)
    val byOriginal = unanimous.toSeq.flatMap { case (t, o) =>
      filmsByKey.getOrElse(o, Nil).distinctBy(_._1) match {
        case Seq((id, f)) if gainsVenueTitle(MeasuredListing(spelling(t)), f) => Some(id -> spelling(t))
        case _ => None
      }
    }
    byOriginal.groupMap(_._1)(_._2).map { case (id, ts) => id -> ts.distinct.sorted }
  }
  /** Each listing publishing an original title apart from its title: the title's key, the original's, and the title. */
  private def translatedTitles(listings: Iterable[MeasuredListing]): Seq[(String, String, String)] =
    listings.iterator.flatMap(l => l.originalTitle.map(o => (key(l.title), key(o), l.title)))
      .filter { case (t, o, _) => t.nonEmpty && o.nonEmpty && t != o }.toSeq
  /** Does the record `f` gain the venue's title `titled` ([[venueTitles]]): a title that does not name it already, bills no
   *  other stage work and numbers no other instalment? */
  private def gainsVenueTitle(titled: MeasuredListing, f: Film): Boolean =
    !NamingRelations(titleRelation(titled, f).value) && !StageRelays.namesAnotherStageWork(titled, f) &&
      numeralRelation(titled, f) != Category("different")

  /** The second way a venue publishes a record's title in its language — asked per title key, of that key's
   *  listings and the records their own searches and walks reached (so it is local to the key, as the live
   *  corpus keeps it): listings of one title whose own
   *  director and year single out ONE record of `films` (the director the same person, the year within
   *  one) — "Vincent. Legenda oceanu" [2025] {Reza Memari} is TMDB's English-only "The Last Whale Singer",
   *  so a sibling listing billing that title bare reads it as the record's alternative title, not an
   *  overlap. Read so only when every listing of the title whose facts single out a record single out the
   *  same one, no record of `films` their years do not rule out carries the title whole already (as its title, original
   *  or alternative title — this one or another), the title is no piece of the record's own (a tour's name is
   *  not its São Paulo film's), contains no OTHER record its years do not rule out, is no double bill's, and is no stage
   *  relay of another stage work than the record's ([[StageRelays.namesAnotherStageWork]]). */
  def titlesByFacts(listings: Iterable[MeasuredListing], films: Iterable[(TmdbId, Film)]): Seq[(TmdbId, String)] = {
    val pool = films.toSeq
    singledByFacts(listings, pool).groupBy(_._1).toSeq.flatMap { case (_, ls) =>
      // A listing whose facts single out no record here, or several, says nothing; one singling out another denies.
      ls.map(_._3).filter(_.sizeIs == 1).distinct match {
        case Seq(Seq(id)) =>
          ls.map(_._2).minOption.flatMap(spelling =>
            Option.when(learnedByFacts(spelling, ls.flatMap(_._4).distinct, id, pool))(id -> spelling))
        case _ => None
      }
    }
  }
  /** Each listing whose own director and year may single out a record of `pool`: its title's key, its title, the records
   *  its facts single out, and its year. A bill's title names two works: its facts may single out one, but the title is
   *  no record's own. */
  private def singledByFacts(listings: Iterable[MeasuredListing], pool: Seq[(TmdbId, Film)]): Seq[(String, String, Seq[TmdbId], Option[Int])] =
    listings.iterator.filter(l => l.directors.nonEmpty && !BillJoins.joinsWorks(l.title)).flatMap { l =>
      l.statedYear.map { year =>
        val ids = pool.collect { case (id, f) if f.year.exists(FactRelations.yearsNear(_, year)) &&
          creditsItsDirector(l, f) => id }.distinct
        (key(l.title), l.title, ids, l.statedYear)
      }
    }.filter(_._1.nonEmpty).toSeq
  /** Is `spelling`, whose listings' facts (their `years`) single out the record `id`, learned as its title?
   *  A title some record of the pool carries already is that record's to answer for ("Obcy" is Ozon's
   *  2025 film however a 2026 listing's facts lean): only a title no record its years do not rule out names is
   *  learned. PL "Ktoś całkiem obcy" [2024, 2026] {Brandt Andersen} is his "I Was a Stranger", titled in Arabic and
   *  English only, not Foley's 2007 "Perfect Stranger", whose Polish title it is.
   *  Nor a title pointing at ANOTHER record its facts do not rule out: "BTS World Tour 'ARIRANG' In Buenos
   *  Aires: Live" credits the tour's director, whom only the São Paulo record carries, while its title
   *  names the Buenos Aires one ("…: Live Viewing"). */
  private def learnedByFacts(spelling: String, years: Seq[Int], id: TmdbId, pool: Seq[(TmdbId, Film)]): Boolean = {
    def relation(f: Film) = titleRelation(MeasuredListing(spelling), f).value
    // A title that is a piece of the record's own ("BTS World Tour 'ARIRANG'" of its São Paulo concert
    // film) names the tour, not the record: only a title sharing no part of it, a translation, is learned.
    pool.collectFirst { case (`id`, f) => !ContainingRelations(relation(f)) && !StageRelays.namesAnotherStageWork(MeasuredListing(spelling), f) }
        .getOrElse(false) &&
      !pool.exists { case (_, f) => Rivalling(relation(f)) && !ruledOutByYears(f, years) } &&
      !pool.exists { case (other, f) => other != id && ContainingRelations(relation(f)) && !ruledOutByYears(f, years) }
  }
  /** Do the listings' `years` rule the record `f` out: it is dated, and none of them is within a year of it? */
  private def ruledOutByYears(f: Film, years: Seq[Int]): Boolean =
    f.year.exists(y => years.nonEmpty && years.forall(l => !FactRelations.yearsNear(l, y)))

  /** `f` with the titles venues publish for it ([[venueTitles]]) among its alternative titles. */
  def withVenueTitles(f: Film, titles: Seq[String]): Film =
    if (titles.isEmpty) f else f.copy(alternativeTitles = f.alternativeTitles ++ titles)

  /** Does a year the original title writes ("… (2024)") agree with the film's — within one — when the
   *  yearless comparison drops it? A title that writes no year drops nothing; one that does, against a
   *  film whose year is unknown, is not read as agreeing: nothing else measures that year. */
  private val WrittenYear = """(?<!\d)(?:18|19|20)\d{2}(?!\d)""".r
  private def yearAgrees(title: String, filmYear: Option[Int]): Boolean = {
    val written = WrittenYear.findAllIn(title).map(_.toInt).toSeq
    written.isEmpty || filmYear.exists(y => written.exists(FactRelations.yearsNear(_, y)))
  }

  /** `words` without the film's own `year` written as a bare word of its title: TMDB dates an annual concert's record in
   *  its title ("Andre Rieu's 2026 Christmas Concert Let It Snow"), a venue's original title of it may not. Only the
   *  record's own year, so "Blade Runner 2049" (2017) keeps its number. */
  private def withoutOwnYear(words: Seq[String], year: Option[Int]): Seq[String] =
    year.fold(words)(y => words.filterNot(_ == y.toString))

  /** The listing's own ORIGINAL title against every title of the other side: the same title (or the same once its closing
   *  version tag is dropped, [[BillingParse.versionless]]: "Your Name (re-release)" is "Your Name."), a decorated or delimited
   *  spelling of one ([[containment]], as the title relation reads it), a shared long word, or nothing. */
  def originalTitleRelation(original: Option[String], otherTitles: Seq[String], filmYear: Option[Int] = None): Measure =
    originalFormRelation(original.map(_.trim).filter(_.nonEmpty).map(OriginalForm(_)),
      otherTitles.map(_.trim).filter(_.nonEmpty).map(TitleForm(_)), filmYear)

  /** An original title's comparison forms: its own, and its shapes' keys. */
  private[identity] final case class OriginalForm(text: String) {
    val form: TitleForm = TitleForm(text)
    private lazy val ownShapes: Seq[String] = shapes(Seq(text))
    lazy val shapeKeys: Seq[String] = ownShapes.map(key)
    /** Its delimited segments as words, read for a decoration: "Michael Mann's Manhunter: The Final
     *  Cut"'s "Michael Mann's Manhunter" ends in the film's title. */
    lazy val segmentWords: Seq[Seq[String]] =
      (ownShapes ++ ColonBreak.split(text).headOption.filter(_ != text)).filterNot(_ == text).map(words).filter(_.nonEmpty).distinct
    lazy val longWords: Set[String] = form.words.filter(_.length >= 4).toSet
    /** Its key without the closing version tag it bills ([[BillingParse.versionless]]): "The Lord of the Rings: The Two
     *  Towers – Extended" is the film's own original title, as a cut of it. */
    lazy val versionlessKey: Option[String] = BillingParse(text).versionless.map(key).filter(_.nonEmpty)
  }

  /** [[originalTitleRelation]] over forms normalised once: a node's original title meets every
   *  film of its family's pool, and re-normalising both sides per pair was a sixth of a PL re-resolve. */
  private[identity] def originalFormRelation(original: Option[OriginalForm], others: Seq[TitleForm], filmYear: Option[Int]): Measure =
    original match {
      case None => MissingListing
      case Some(o) =>
        if (others.isEmpty) MissingFilm
        else if (originalMatches(o, others, filmYear)) Category("match")
        else containment(Seq(o.form), o.shapeKeys, others, undecorated = o.segmentWords).getOrElse {
          if (others.exists(t => (t.words.filter(_.length >= 4).toSet intersect o.longWords).nonEmpty)) Category("overlap")
          else Category("disjoint")
        }
    }
  /** Is the original title one of `others`: the same title — or the film's without its trailing gloss ("TKT
   *  (T'inquiète)") or its own without its version tag — a typo apart, the same in Latin letters, or the same once years
   *  and seasons are dropped: "The Metropolitan Opera: Così fan tutte (2026)" is "The Metropolitan Opera 2026/27: Così
   *  fan tutte" (the year is measured apart)? */
  private def originalMatches(o: OriginalForm, others: Seq[TitleForm], filmYear: Option[Int]): Boolean =
    others.exists(t => t.key == o.form.key || t.unglossedKey.contains(o.form.key) || o.versionlessKey.contains(t.key)) ||
      others.exists(t => oneTypoApart(o.form.words, t.words)) ||
      others.exists(_.latinKey == o.form.latinKey) ||
      (yearAgrees(o.text, filmYear) && others.exists(t => t.yearlessWords.nonEmpty &&
        (t.yearlessWords == o.form.yearlessWords || withoutOwnYear(t.yearlessWords, filmYear) == o.form.yearlessWords)))
}
