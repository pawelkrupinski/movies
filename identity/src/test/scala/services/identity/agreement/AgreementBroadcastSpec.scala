package services.identity.agreement

import services.identity.ModelResolution
import HeldFamilyAnswers.silent
import services.identity.{FilmTable, ForwardingIdentityLookups, IdentityCalibration, IdentityLookups, PagedLookups}
import services.identity.measures.{Listing, Resolution, ResolverDecision}
import services.identity.measures.{Film, IdentityMeasures}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, Question, ScreeningDays, VoterFamily}
import models.{KinoMuza, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

import java.time.LocalDate
import ratchets.testsupport.ThePoint.thePoint

/** The broadcast date join on the agreement's way to the projection: a cluster billing a stage work that screens on the
 *  day one record of it was broadcast takes that record; an encore, only when its title bills the house or season. */
class AgreementBroadcastSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  /** UK venues: the Royal Ballet & Opera's banners are a cinema season there alone (cinema-season-banners.tsv). */
  private val Feltham = models.UkRoster("CineworldFeltham")
  private val Acton   = models.UkRoster("ActOneActon")

  private val metSamson = FilmTable.F(1703624, "The Metropolitan Opera 2026/27: Samson et Dalila", 2026, "", 0, popularity = 1.0,
    released = Some(LocalDate.of(2026, 12, 5)))
  private val metMacbeth = FilmTable.F(1703622, "The Metropolitan Opera 2026/27: Macbeth", 2026, "", 0, popularity = 1.0,
    released = Some(LocalDate.of(2026, 10, 17)))
  private val metFanciulla = FilmTable.F(1703629, "The Metropolitan Opera 2026/27: La Fanciulla del West", 2027, "", 0, popularity = 1.0,
    released = Some(LocalDate.of(2027, 1, 23)))
  private val rboSamson = FilmTable.F(1800001, "Royal Ballet & Opera 2026/27: Samson et Dalila", 2027, "", 0, popularity = 1.0,
    released = Some(LocalDate.of(2027, 3, 2)))
  private val film1949 = FilmTable.F(29993, "Samson and Delilah", 1949, "Cecil B. DeMille", 131, alternatives = Seq("Samson i Dalila"),
    released = Some(LocalDate.of(1949, 12, 21)))
  private val table = new FilmTable(Seq(metSamson, metMacbeth, metFanciulla, rboSamson, film1949), normalizer)

  private def screening(title: String, days: String*): Listing =
    FilmTable.listing(Multikino, title).copy(screenings = ScreeningDays.of(days.map(LocalDate.parse)))

  /** The model's answer for `listing` alone: no film, below its threshold. */
  private def undecided(listing: Listing): Resolution =
    ModelResolution.of(ResolverDecision(Seq(listing.key), None, 0.1, ResolverDecision.Basis.BelowThreshold, Nil)())

  private def decided(listing: Listing): ResolverDecision = decidedIn(table)(listing)
  private def decidedIn(table: FilmTable)(listing: Listing): ResolverDecision = {
    val resolution = undecided(listing)
    PinnedStage(silent, table, new InMemoryAgreementVerdicts, tmdb = Some(table)).apply(resolution, Map(listing.key -> listing).get, version = 1).decisions.head
  }

  "a stage work screening on a production's broadcast day" should "take that production, whatever its title leaves out" in {
    // PL Kino Amok's "Samson i Dalila" on 5 December 2026: the Met's live broadcast, not DeMille's 1949 film nor RBO's staging
    val taken = decided(screening("Samson i Dalila", "2026-12-05"))
    (taken.film, taken.basis) shouldBe ((Some(metSamson.tmdb), ResolverDecision.Basis.Broadcast))
    taken.explanation.last should include ("2026-12-05")
    // Kino Powiśle bills it run into the house's word
    decided(screening("Opera-samson i dalila", "2026-12-05")).film shouldBe Some(metSamson.tmdb)
  }

  it should "take one broadcast its film database holds twice by the record every listing of it takes" in {
    // UK Flicks' "Royal Opera House: Carmen" on 10 November 2026: TMDB holds the broadcast as 1151422 "Royal Opera House:
    // Carmen" and 1702759 "Royal Ballet & Opera 2026/27: Carmen". Once the season's search reached the second record, two
    // records aired that day and the join took neither — the season's record is the one (StageRelays.broadcastRecordOrder)
    val rohCarmen = FilmTable.F(1151422, "Royal Opera House: Carmen", 2026, "", 0, popularity = 1.0, released = Some(LocalDate.of(2026, 11, 10)))
    val rboCarmen = FilmTable.F(1702759, "Royal Ballet & Opera 2026/27: Carmen", 2026, "", 0, popularity = 1.0, released = Some(LocalDate.of(2026, 11, 10)))
    val listing = screening("Royal Opera House: Carmen", "2026-11-10")
    def recordOf(f: FilmTable.F) = TmdbId(f.id) -> new FilmTable(Seq(f), normalizer).film(TmdbId(f.id)).answered.flatten.get
    decidedIn(new FilmTable(Seq(rohCarmen), normalizer))(screening("Royal Opera House: Carmen", "2026-11-10")).film shouldBe Some(rohCarmen.tmdb)
    decidedIn(new FilmTable(Seq(rohCarmen, rboCarmen), normalizer))(screening("Royal Opera House: Carmen", "2026-11-10")).film shouldBe Some(rboCarmen.tmdb)
    // …and so when the cluster's listings reach one record each, neither denied beside the other in any one's pool
    Broadcast.take(Seq(listing), services.identity.measures.Evidence.of(_, None).measured, Seq(recordOf(rohCarmen), recordOf(rboCarmen)))()
      .toOption.flatten.map(_.film) shouldBe Some(rboCarmen.tmdb)
  }

  it should "take none on another day, unless the title bills the production's house or season" in {
    // a bare title days after the broadcast says nothing of which staging it is
    decided(screening("Samson i Dalila", "2026-12-26")).film shouldBe None
    // PL Kino Kijów's retransmission three weeks on, its title naming the season
    decided(screening("OPERA 2026/2027 - SAMSON I DALILA- RETRANSMISJA", "2026-12-26")).film shouldBe Some(metSamson.tmdb)
    // …but none long after the broadcast, nor before it
    decided(screening("OPERA 2026/2027 - SAMSON I DALILA- RETRANSMISJA", "2027-06-26")).film shouldBe None
    decided(screening("OPERA 2026/2027 - SAMSON I DALILA- RETRANSMISJA", "2026-12-01")).film shouldBe None
    // UK Flicks venues' encores three days on, the house run into one camel-cased word
    decided(screening("MetOpera: La Fanciulla del West", "2027-01-26")).film shouldBe Some(metFanciulla.tmdb)
    decided(screening("MetOpera: Samson et Dalila", "2026-12-08")).film shouldBe Some(metSamson.tmdb)
  }

  it should "take none for a title billing another house, though the work and day are the record's" in {
    // US Regal's "Opéra National de Paris: La fanciulla del West" on the Met's broadcast day shares only "opera" with it
    decided(screening("Opéra National de Paris: La fanciulla del West", "2027-01-23")).film shouldBe None
    decided(screening("The Metropolitan Opera: La Fanciulla del West", "2027-01-23")).film shouldBe Some(metFanciulla.tmdb)
  }

  /** A film database holding the Met's productions under the house's own title, found by the work's name. */
  private final class Productions(val family: VoterFamily, records: Map[String, SourceRecord]) extends FamilyAnswers {
    def titled(text: String): Answer[Seq[SourceHit]] = Answer.Known(records.toSeq.sortBy(_._1).collect {
      case (id, record) if IdentityMeasures.key(record.film.title).endsWith(IdentityMeasures.key(text)) =>
        SourceHit(id, record.film.title, None, record.film.year) })
    def directedBy(name: String): Answer[Seq[SourceHit]] = Answer.Known(Nil)
    def record(id: String): Answer[Option[SourceRecord]] = Answer.Known(records.get(id))
  }
  private val rtProductions = Map(
    "the_metropolitan_opera_la_fanciulla_del_west" -> SourceRecord(Film("The Metropolitan Opera: La Fanciulla del West",
      runtime = Some(195), directors = Some(Seq("Richard Jones")))),
    "the_metropolitan_opera_macbeth" -> SourceRecord(Film("The Metropolitan Opera: Macbeth", runtime = Some(209),
      directors = Some(Seq("Louisa Proske")))),
    "royal_opera_macbeth" -> SourceRecord(Film("Royal Opera House: Macbeth", year = Some(2018), directors = Some(Seq("Phyllida Lloyd")))))
  private def credited(listing: Listing, records: Map[String, SourceRecord] = rtProductions): ResolverDecision = creditedAll(Seq(listing), records)
  /** The stage's decision on ONE cluster of `listings`. */
  private def creditedAll(listings: Seq[Listing], records: Map[String, SourceRecord] = rtProductions): ResolverDecision = {
    val families = silent + (VoterFamily.RottenTomatoes -> new Productions(VoterFamily.RottenTomatoes, records))
    val resolution = ModelResolution.of(ResolverDecision(listings.map(_.key), None, 0.1, ResolverDecision.Basis.BelowThreshold, Nil)())
    PinnedStage(families, table, new InMemoryAgreementVerdicts, tmdb = Some(table)).apply(resolution, listings.map(l => l.key -> l).toMap.get, version = 1).decisions.head
  }
  private def rbo(work: String, director: Option[String], days: String*): Listing =
    FilmTable.listing(Feltham, s"RBO Cinema Season 2026-27: $work", director = director).copy(screenings = ScreeningDays.of(days.map(LocalDate.parse)))

  "a title billing another house" should "take the production a film database credits with the very director the venue credits" in {
    // UK Flicks' "RBO Cinema Season 2026-27" relays the Met's 2026/27 productions (labels.tsv, the review page 10-06): the
    // venues credit Richard Jones and Louisa Proske, who staged the Met's — the banner names a distributor, not the house
    val fanciulla = credited(rbo("La Fanciulla Del West", Some("Richard Jones"), "2027-01-26"))
    (fanciulla.film, fanciulla.basis) shouldBe ((Some(metFanciulla.tmdb), ResolverDecision.Basis.Broadcast))
    credited(rbo("Macbeth", Some("Louisa Proske"), "2026-10-20")).film shouldBe Some(metMacbeth.tmdb)
  }

  it should "take none where the venue credits nobody, or another director, or only another house's production credits its director" in {
    // the banner alone still names another house (US Regal's "Opéra National de Paris: La fanciulla del West" credits nobody)
    credited(rbo("La Fanciulla Del West", None, "2027-01-26")).film shouldBe None
    credited(rbo("Macbeth", Some("Phyllida Lloyd"), "2026-10-20")).film shouldBe None
    // the credit must be the RECORD's house's production: a Royal Opera Macbeth crediting the venue's director is no Met's
    credited(rbo("Macbeth", Some("Louisa Proske"), "2026-10-20"),
      Map("royal_opera_macbeth" -> SourceRecord(Film("Royal Opera House: Macbeth", directors = Some(Seq("Louisa Proske")))))).film shouldBe None
    credited(FilmTable.listing(Multikino, "Opéra National de Paris: La fanciulla del West")
      .copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2027, 1, 23))))).film shouldBe None
  }

  // UK recapture 2026-10-13 (recording 38363428661): Lighthouse Poole's "RBO: Macbeth - Cert TBC" and Pocklington's
  // "Royal Ballet & Opera: Macbeth" credit nobody, in the cluster of Flicks' and Cineworld's "RBO Cinema Season 2026-27:
  // Macbeth" crediting Louisa Proske — and their one listing each withheld the Met's record from all 58 (82 right takes)
  "a relay crediting nobody in a cluster whose listings credit the production" should "take the production with them" in {
    val poole       = FilmTable.listing(Acton, "RBO: Macbeth - Cert TBC").copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 10, 20))))
    val pocklington = FilmTable.listing(Acton, "Royal Ballet & Opera: Macbeth").copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 10, 20))))
    // …and the encore's mark is the cluster's too: The Forum Northallerton's "RBO: MACBETH (MET)" spells its houses in no word a
    // banner reads, and alone, three days after the broadcast, says nothing of which staging it is
    val northallerton = FilmTable.listing(Acton, "RBO: MACBETH (MET)").copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 10, 20))))
    val taken = creditedAll(Seq(rbo("Macbeth", Some("Louisa Proske"), "2026-10-20"), poole, pocklington, northallerton))
    (taken.film, taken.basis) shouldBe ((Some(metMacbeth.tmdb), ResolverDecision.Basis.Broadcast))
    creditedAll(Seq(northallerton)).film shouldBe None
    creditedAll(Seq(rbo("La Fanciulla Del West", Some("Richard Jones"), "2027-01-26"),
      FilmTable.listing(Acton, "RBO: La Fanciulla del West - Cert TBC").copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2027, 1, 26))))))
      .film shouldBe Some(metFanciulla.tmdb)
  }

  // prod UK 2026-10-28 (worker 55d5aaf): Cineworld's 73 "RBO Cinema Season 2026-27: La Fanciulla Del West" flipped none <->
  // the Met's record every 2-6 minutes, 4,322 take changes by 07:00Z. The cluster's fill read a TMDB answer its store did
  // not hold — its Flicks page unread — so the verdict was read for that pass and kept nowhere, the cluster waiting on
  // TMDB until something was filed. A scrape elsewhere in the family handed the stage a new decision for the same cluster
  // at the same version: the wait was not due, the verdict read was gone, and the cluster took none; the next filing made
  // it due, and it took the Met's record again. Since the blind wait names the page it waits on (R1, the owner's option A,
  // 2026-12-05), the take waits with it: no film until the page is read, never one read blind
  "a cluster whose verdict was read blind" should "take the same at the same answers, whichever decision object holds it" in {
    val families = silent + (VoterFamily.RottenTomatoes -> new Productions(VoterFamily.RottenTomatoes, rtProductions))
    val flicks   = "https://www.flicks.co.uk/movie/rbo-cinema-season-2026-27-la-fanciulla-del-west/"
    val listings = Seq(Feltham, Acton).map(venue => FilmTable.listing(venue, "RBO Cinema Season 2026-27: La Fanciulla Del West",
      director = Some("Richard Jones")).copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2027, 1, 26))), page = Some(flicks)))
    // the listings site's page, not read yet: a gap to everything reading it, no fact to the catalogue-blind read
    var pageRead = false
    val unread = new IdentityLookups {
      def hasDetail(listing: Listing): Boolean                  = listing.page.isDefined
      def detail(listing: Listing): Answer[Option[DetailFacts]] = if listing.page.isDefined && !pageRead then Answer.Unknown else Answer.Known(None)
      def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = table.candidates(query)
      def film(id: TmdbId): Answer[Option[Film]]  = table.film(id)
    }
    val stage = PinnedStage(families, unread, new InMemoryAgreementVerdicts, tmdb = Some(unread))
    def model = ModelResolution.of(ResolverDecision(listings.map(_.key), None, 1.0, ResolverDecision.Basis.Vetoed, Nil)())
    val byKey = listings.map(l => l.key -> l).toMap
    // the same listings and answers, at the same version, each pass a new decision as a re-resolve of the family hands it
    val takes = Seq(1L, 1L, 1L, 2L, 2L).map(version => stage.apply(model, byKey.get, version).decisions.head)
    takes.map(_.film).distinct shouldBe Seq(None)
    stage.waits.outcomeOf(takes.last) shouldBe a[services.identity.measures.TakeOutcome.Pending]
    // the page read: the production broadcast on its day
    pageRead = true
    val read = stage.apply(model, byKey.get, 3L).decisions.head
    thePoint {
      (read.film, read.basis) shouldBe ((Some(metFanciulla.tmdb), ResolverDecision.Basis.Broadcast))
    }
  }

  it should "take none where no listing of the cluster credits it, or a listing credits another production's director" in {
    creditedAll(Seq(rbo("Macbeth", None, "2026-10-20"),
      FilmTable.listing(Acton, "Royal Ballet & Opera: Macbeth").copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 10, 20)))))).film shouldBe None
    // a listing's own credit is its own: one crediting the Royal Opera's director borrows no sibling's
    creditedAll(Seq(rbo("Macbeth", Some("Louisa Proske"), "2026-10-20"),
      FilmTable.listing(Acton, "Royal Ballet & Opera: Macbeth", director = Some("Phyllida Lloyd"))
        .copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 10, 20)))))).film shouldBe None
  }

  it should "take none against a fact the listing states, nor for a title billing no stage work" in {
    val dated = FilmTable.listing(KinoMuza, "Samson i Dalila", year = Some(1949)).copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 12, 5))))
    decided(dated).basis should not be ResolverDecision.Basis.Broadcast
    decided(screening("Lalka", "2026-12-05")).film shouldBe None
  }

  private def decidedPaged(listing: Listing, page: DetailFacts): ResolverDecision = {
    val resolution = undecided(listing)
    val lookups = PagedLookups.onEveryPage(table, page)
    PinnedStage(silent, lookups, new InMemoryAgreementVerdicts, tmdb = Some(lookups)).apply(resolution, Map(listing.key -> listing).get, version = 1).decisions.head
  }

  // prod UK 2026-10-06 (the re-capture read Flicks' pages): Flicks links "MetOpera: Samson et Dalila" — the Met's encore on
  // 8 December 2026 — to its 2018–19 season page, which states 2018. That is Flicks' catalogue claim, not the venue's: a
  // year only a listings site's catalogue entry states stands against no broadcast record, as it rules out no film
  "a relay whose listings site's catalogue entry states another year" should "still take the production broadcast on its day" in {
    val stale = DetailFacts(Some(2018), Nil, Some(184), None, Seq("USA"))
    val flicks = screening("MetOpera: Samson et Dalila", "2026-12-08").copy(page = Some("https://www.flicks.co.uk/movie/met-opera-samson-et-dalila/"))
    decidedPaged(flicks, stale).film shouldBe Some(metSamson.tmdb)
    // the venue's own page stating it is the venue's fact: it stands against the record
    decidedPaged(flicks.copy(page = Some("https://kino.example/samson")), stale).film shouldBe None
  }

  // the resolver rule R1 (no temporary wrong resolves): the catalogue-blind read's answers are gathered up front, and a gap
  // among them takes no film, though the searches answered already find it -- the relay stays undecided until every one
  // is answered, then takes the production
  "a relay one of whose catalogue-blind searches is not answered yet" should "take nothing until it is, then the production broadcast on its day" in {
    val stale   = DetailFacts(Some(2018), Nil, Some(184), None, Seq("USA"))
    val flicks  = screening("MetOpera: Samson et Dalila", "2026-12-08").copy(page = Some("https://www.flicks.co.uk/movie/met-opera-samson-et-dalila/"))
    val queried = new java.util.concurrent.atomic.AtomicBoolean(false)
    val lookups = PagedLookups.onEveryPage(new ForwardingIdentityLookups(table) {
      override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = query match {
        case _: CandidateQuery.Imdb if !queried.get => Answer.Unknown
        case _                                      => table.candidates(query)
      }
    }, stale)
    val stage = PinnedStage(silent, lookups, new InMemoryAgreementVerdicts, tmdb = Some(lookups))
    val model = undecided(flicks)
    stage.apply(model, Map(flicks.key -> flicks).get, version = 1).decisions.head.film shouldBe None
    queried.set(true)
    thePoint {
      stage.apply(model, Map(flicks.key -> flicks).get, version = 2).decisions.head.film shouldBe Some(metSamson.tmdb)
    }
  }

  /** The model's own take of `film` for `listing`, read by the stage. */
  private def corrected(listing: Listing, film: Int): ResolverDecision = {
    val resolution = ModelResolution.of(ResolverDecision(Seq(listing.key), Some(TmdbId(film)), 0.99, ResolverDecision.Basis.OwnMatch, Seq(s"own match $film"))())
    PinnedStage(silent, table, new InMemoryAgreementVerdicts, tmdb = Some(table)).apply(resolution, Map(listing.key -> listing).get, version = 1).decisions.head
  }

  // prod PL 2026-10-06: Kino Amok's bare "Manon" on 3 April 2027, the Met's broadcast day — the model took Clouzot's 1949
  // film by IMDb's suggestion (the re-capture's release dates leave the Met's record no rival), as an agreed take of it
  // would have yielded to the relay
  "a model take for a stage work screening on a production's broadcast day" should "switch to that production" in {
    val taken = corrected(screening("Samson i Dalila", "2026-12-05"), film1949.id)
    (taken.film, taken.basis) shouldBe ((Some(metSamson.tmdb), ResolverDecision.Basis.Corrected))
    taken.explanation.last should startWith ("corrected from 'Samson and Delilah' (1949) — ")
    taken.explanation.last should include ("2026-12-05")
  }

  it should "stand on another day, for a title billing no stage work, against a fact the listing states, or taking the production" in {
    corrected(screening("Samson i Dalila", "2026-12-26"), film1949.id).basis shouldBe ResolverDecision.Basis.OwnMatch
    corrected(screening("Lalka", "2026-12-05"), film1949.id).basis shouldBe ResolverDecision.Basis.OwnMatch
    val dated = FilmTable.listing(KinoMuza, "Samson i Dalila", year = Some(1949)).copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 12, 5))))
    thePoint {
      corrected(dated, film1949.id).basis shouldBe ResolverDecision.Basis.OwnMatch
      corrected(screening("Samson i Dalila", "2026-12-05"), metSamson.id).basis shouldBe ResolverDecision.Basis.OwnMatch
      // a house's production taken is no screen adaptation to correct: UK "Met Opera 2026-27: Così fan tutte" ×151, the Met's
      // record, stands though one venue's day is another house's broadcast
      corrected(screening("Samson i Dalila", "2026-12-05"), rboSamson.id).basis shouldBe ResolverDecision.Basis.OwnMatch
    }
  }

  /** `table` as a store holding `undated`'s records as they were filed before records kept the whole day: their year
   *  alone, their day `Unknown` until [[reread]]. */
  private final class YearOnlyRecords(table: FilmTable, undated: Set[Int]) extends IdentityLookups {
    private val stale = scala.collection.mutable.Set.from(undated)
    def reread(id: Int): Unit = { stale -= id; () }
    def hasDetail(listing: Listing): Boolean                  = table.hasDetail(listing)
    def detail(listing: Listing): Answer[Option[DetailFacts]] = table.detail(listing)
    def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = table.candidates(query)
    def film(id: TmdbId): Answer[Option[Film]]  =
      if stale(id.value) then table.film(id) match { case Answer.Known(f) => Answer.Known(f.map(_.copy(released = None))); case other => other } else table.film(id)
    override def releaseDay(id: TmdbId): Answer[Option[LocalDate]] = if stale(id.value) then Answer.Unknown else super.releaseDay(id)
  }

  /** The one record the stage waits on, and has asked for once, is the Met's. */
  private def shouldAskForMetSamsonAlone(stage: AgreementStage, asked: Seq[Set[Question]]): Unit = {
    stage.wanted.collect { case Question.Record(id) => id } shouldBe Set(metSamson.tmdb)
    asked.flatMap(_.collect { case Question.Record(id) => id }) shouldBe Seq(metSamson.tmdb)
    ()
  }

  "a stored record of the billed work holding only its year" should "be read again before the day decides, and then taken" in {
    // prod 2026-10-05: 88% of the season relays' stored records predate the whole day (PL "Samson i Dalila" never fired)
    val listing = screening("Samson i Dalila", "2026-12-05")
    val stored  = new YearOnlyRecords(table, Set(metSamson.id, metMacbeth.id))
    val asked   = scala.collection.mutable.Buffer.empty[Set[Question]]
    val stage   = PinnedStage(silent, stored, new InMemoryAgreementVerdicts, ask = asked += _, tmdb = Some(stored))
    val resolution = undecided(listing)
    // the Met's record states no day: no take yet — it is asked again, and only it (Macbeth bills another work)
    stage.apply(resolution, Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe None
    shouldAskForMetSamsonAlone(stage, asked.toSeq)
    // read again, it states its day, and the screening day takes it
    stored.reread(metSamson.id)
    val taken = stage.apply(resolution, Map(listing.key -> listing).get, version = 2).decisions.head
    thePoint {
      (taken.film, taken.basis) shouldBe ((Some(metSamson.tmdb), ResolverDecision.Basis.Broadcast))
      stage.wanted.collect { case Question.Record(id) => id } shouldBe empty
    }
  }

  // prod UK 2026-10-18: Theatr Gwaun Fishguard's bare "Romeo and Juliet" on 25 May 2027, the RBO 2026/27 relay's day (its
  // synopsis: "The Royal Ballet … Approximate runtime: 2 hours and 50 minutes"), stayed the model's pooled take of
  // Zeffirelli's 1968 film: the relay's stored record held its year alone, and a correction waited on no record's day
  "a model take whose relay's stored record holds only its year" should "read the record again, and then switch to it" in {
    val listing = screening("Samson i Dalila", "2026-12-05")
    val stored  = new YearOnlyRecords(table, Set(metSamson.id))
    val filed   = scala.collection.mutable.Set.empty[String]
    val asked   = scala.collection.mutable.Buffer.empty[Set[Question]]
    val stage   = PinnedStage(silent, stored, new InMemoryAgreementVerdicts, ask = asked += _, tmdb = Some(stored), changes = _ => Some(filed.toSet))
    val resolution = ModelResolution.of(ResolverDecision(Seq(listing.key), Some(TmdbId(film1949.id)), 0.99, ResolverDecision.Basis.PooledMatch,
      Seq(s"pooled ${film1949.id}"))())
    def apply(version: Long) = stage.apply(resolution, Map(listing.key -> listing).get, version).decisions.head
    // the Met's record states no day: no film while it is read again (R1: the model's take is no take the full data
    // makes), Pending, and the record is asked again
    val waiting = apply(1)
    waiting.film shouldBe None
    stage.waits.outcomeOf(waiting) shouldBe a[services.identity.measures.TakeOutcome.Pending]
    shouldAskForMetSamsonAlone(stage, asked.toSeq)
    // read again, it states its day, and the screening day switches the take to it
    stored.reread(metSamson.id)
    filed += AgreementStage.recordReadId(TmdbId(metSamson.id))
    val taken = apply(2)
    thePoint {
      (taken.film, taken.basis) shouldBe ((Some(metSamson.tmdb), ResolverDecision.Basis.Corrected))
      stage.wanted.collect { case Question.Record(id) => id } shouldBe empty
    }
  }

  // the no-drift principle (docs/design/identity-no-drift.md): whether a year-only record still holds the day's take is
  // the question memory's to say — read again, it waits no more — never whether THIS stage asked it: a stage that never
  // did (a whole resolve, a restart) waited on it for good
  "a year-only record read again and still holding its year alone" should "hold no take, in a stage that never asked it too" in {
    val listing = screening("Samson i Dalila", "2027-03-02")   // the RBO's broadcast day
    val stored  = new YearOnlyRecords(table, Set(metSamson.id))
    var reread  = false
    def stageOver() = PinnedStage(silent, stored, new InMemoryAgreementVerdicts, tmdb = Some(stored), attempted = { case Question.Record(id) => reread && id == TmdbId(metSamson.id); case _ => false })
    val resolution = undecided(listing)
    val running = stageOver()
    running.apply(resolution, Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe None   // the Met's day first
    reread = true
    val whole = stageOver().apply(resolution, Map(listing.key -> listing).get, version = 2).decisions.head
    thePoint {
      (whole.film, whole.basis) shouldBe ((Some(rboSamson.tmdb), ResolverDecision.Basis.Broadcast))
      running.apply(resolution, Map(listing.key -> listing).get, version = 2).decisions.head.film shouldBe whole.film
    }
  }

  "a stage relay whose days could not be read" should "wait, asking nothing, and be taken once a read gives its days" in {
    val unread  = FilmTable.listing(Multikino, "Samson i Dalila").copy(screenings = ScreeningDays.Unknown)
    val asked   = scala.collection.mutable.Buffer.empty[Set[Question]]
    val stage   = PinnedStage(silent, table, new InMemoryAgreementVerdicts, ask = asked += _, tmdb = Some(table))
    def decided(listing: Listing, version: Long) = stage.apply(ModelResolution.of(ResolverDecision(Seq(listing.key), None, 0.1,
      ResolverDecision.Basis.BelowThreshold, Nil)()),
      Map(listing.key -> listing).get, version).decisions.head
    decided(unread, 1).film shouldBe None
    (stage.wanted.collect { case Question.Record(id) => id }, asked.flatMap(_.collect { case Question.Record(id) => id })) shouldBe ((Set.empty, Nil))
    decided(unread.copy(screenings = ScreeningDays.of(Seq(LocalDate.of(2026, 12, 5)))), 2).film shouldBe Some(metSamson.tmdb)
    // unknown days are no days and no season, but never "screens on none"
    (ScreeningDays.Unknown.isEmpty, ScreeningDays.Unknown.days, unread.broadcastSeason) shouldBe ((false, Nil, None))
    (ScreeningDays.Unknown ++ ScreeningDays.of(Seq(LocalDate.of(2026, 12, 5)))).isUnknown shouldBe true
  }

  "a stored record of the billed work holding only its year" should "be read again until the memory says it was: a record TMDB still dates by its year is then taken as dating none" in {
    val listing = screening("Samson i Dalila", "2026-12-05")
    val stored  = new YearOnlyRecords(table, Set(metSamson.id))   // never gains its day
    var reread  = false
    val asked   = scala.collection.mutable.Buffer.empty[Set[Question]]
    val stage   = PinnedStage(silent, stored, new InMemoryAgreementVerdicts, ask = asked += _, tmdb = Some(stored), attempted = { case Question.Record(id) => reread && id == TmdbId(metSamson.id); case _ => false })
    val resolution = undecided(listing)
    def apply(version: Long) = stage.apply(resolution, Map(listing.key -> listing).get, version).decisions.head
    apply(1).film shouldBe None
    // other answers filed meanwhile: still waiting on the read, asked for again (the queue's memory spares a second ask)
    apply(2).film shouldBe None
    stage.wanted.collect { case Question.Record(id) => id } shouldBe Set(metSamson.tmdb)
    // the read answered (the asker marks it so), the record still year-only: waited on no more, and asked no more
    reread = true
    asked.clear()
    thePoint {
      apply(3).film shouldBe None
      apply(4).film shouldBe None
      stage.wanted.collect { case Question.Record(id) => id } shouldBe empty
      asked.flatMap(_.collect { case Question.Record(id) => id }) shouldBe empty
    }
  }

  // The settle rule (docs/design/identity-questions.md, step 4): no clock ends a wait. A record's read is waited on until it
  // is filed or attempted — a read that failed ends the wait as a filed one does, a day passing does not.
  it should "be waited on until its read is attempted, not for a while: a failed read ends the wait though nothing is filed" in {
    val listing = screening("Samson i Dalila", "2026-12-05")
    val stored  = new YearOnlyRecords(table, Set(metSamson.id))
    var failed  = false
    val clock   = new _root_.tools.MutableClock(java.time.Instant.parse("2026-11-01T12:00:00Z"))
    val stage   = AgreementStageFixture(silent, stored, normalizer, IdentityCalibration.resolver, tmdbOf = _ => Answer.Known(None),
      new InMemoryAgreementVerdicts, clock = clock, tmdb = Some(stored), changes = _ => Some(Set.empty),
      attempted = { case Question.Record(id) => failed && id == TmdbId(metSamson.id); case _ => false })
    val resolution = undecided(listing)
    def apply() = stage.apply(resolution, Map(listing.key -> listing).get, version = 1).decisions.head
    apply().film shouldBe None
    clock.advanceSeconds(java.time.Duration.ofDays(2).toSeconds)
    apply()
    stage.wanted.collect { case Question.Record(id) => id } shouldBe Set(metSamson.tmdb)   // two days on: still waited on
    failed = true
    thePoint {
      apply().film shouldBe None                                                         // its read failed: waited on no more
      stage.wanted.collect { case Question.Record(id) => id } shouldBe empty
    }
  }

  /** What the stage takes for `listing` once its families' verdict agrees on DeMille's 1949 film, read of a verdict held, over `tmdb`. */
  private def agreedTake(listing: Listing, tmdb: IdentityLookups = table): AgreementTakes.Took = {
    val record  = SourceRecord(Film("Samson and Delilah", None, Seq("Samson i Dalila"), Some(1949), Some(131), Some(Seq("Cecil B. DeMille")), None, None), Map("tmdb" -> film1949.id.toString))
    val agreed  = AgreedFilm(Set(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb), record, Map.empty)
    val model   = undecided(listing).decisions.head
    val cluster = AgreementEvidence.Cluster("c", Seq(listing), 7L)
    PinnedStage(silent, table, new InMemoryAgreementVerdicts, tmdb = Some(tmdb)).pipeline.takes
      .verdictTake(model, cluster, Seq(listing), Some(StoredVerdict("c", 7L, Map.empty, Some(agreed))), _ => None)
  }

  "a screen adaptation the families agree on" should "yield to the relay a stage work's screening day names, and be taken for a title billing none" in {
    val relay = agreedTake(screening("Samson i Dalila", "2026-12-05"))
    (relay.decision.film, relay.decision.basis, relay.vetoed) shouldBe ((Some(metSamson.tmdb), ResolverDecision.Basis.Broadcast, false))
    val film = agreedTake(screening("Lalka", "2026-12-05"))
    thePoint {
      (film.decision.film, film.decision.basis, film.vetoed) shouldBe ((Some(film1949.tmdb), ResolverDecision.Basis.Agreed, false))
    }
  }

  it should "read TMDB for the relay's join only where the billing names a stage work" in {
    def reads(listing: Listing): Int = {
      val read = new java.util.concurrent.atomic.AtomicInteger(0)
      val counting = new ForwardingIdentityLookups(table) {
        override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = { read.incrementAndGet(); super.candidates(query) }
        override def film(id: TmdbId): Answer[Option[Film]]              = { read.incrementAndGet(); super.film(id) }
      }
      agreedTake(listing, counting)
      read.get
    }
    val (stage, plain) = (reads(screening("Samson i Dalila", "2026-12-05")), reads(screening("Lalka", "2026-12-05")))
    thePoint {
      (stage > 0, plain) shouldBe ((true, 0))
    }
  }
}
