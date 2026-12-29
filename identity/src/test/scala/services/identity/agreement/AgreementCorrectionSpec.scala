package services.identity.agreement

import scala.compiletime.asMatchable
import services.identity.ModelResolution
import HeldFamilyAnswers.silent
import services.identity.{FilmTable, ForwardingIdentityLookups, IdentityCalibration, IdentityLookups, SearchDocumentReads}
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, PosterAnswers, PosterHash, PosterQuestion, Question, ScreeningDays, VoterFamily}
import models.{Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** The model's own takes on their way to the projection, read against the evidence that can contradict them
 *  ([[Correction]]): withdrawn when the venues' Filmweb programmes contradict the take, or when the posters and the
 *  families name another film sharing no director with it; switched where two kinds of evidence name the same film. */
class AgreementCorrectionSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer

  /** The stage over `families` and `venuePages`, TMDB's film a gap-free "none", on the pinned clock and the resolver's calibration. */
  private def stageOf(families: Map[VoterFamily, FamilyAnswers], venuePages: IdentityLookups, verdicts: AgreementVerdicts,
                      ask: Set[Question] => Unit = _ => (), changes: AnswerChanges = AnswerChanges.Unknown,
                      posters: PosterAnswers, tmdb: Option[IdentityLookups],
                      correctionsPerApply: Int = AgreementStage.CorrectionsPerApply): AgreementStage =
    AgreementStageFixture(families, venuePages, normalizer, IdentityCalibration.resolver, tmdbOf = _ => Answer.Known(None), verdicts, ask = ask,
      clock = _root_.tools.SpecClock.Pinned, changes = changes, posters = posters, tmdb = tmdb, correctionsPerApply = correctionsPerApply)

  private val venuePoster = "https://kino.example/lalka.jpg"
  private val shown       = PosterHash(0x5a5a5a5a5a5aL)
  private def near(bits: Int) = PosterHash(shown.bits ^ ((1L << bits) - 1))
  private val far         = PosterHash(-1L)

  /** TMDB's two "Lalka"s: Kawalski's 2026 film the model takes, and Has's 1968 one (PL Kino za Rogiem, 2026-10-06). */
  private def table(hasDirector: String = "Wojciech Has") =
    new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 162), FilmTable.F(1002, "Lalka", 1968, hasDirector, 159)), normalizer)
  private val day     = java.time.LocalDate.parse("2026-10-06")
  private val listing = FilmTable.listing(Multikino, "Lalka").copy(poster = Some(venuePoster), screenings = ScreeningDays.of(Seq(day)))
  private val model   = ModelResolution.of(ResolverDecision(Seq(listing.key), Some(TmdbId(1001)), 0.9, ResolverDecision.Basis.OwnMatch, Seq("own match 1001"))())
  private def listingOf: models.ListingKey => Option[Listing] = Map(listing.key -> listing).get

  /** [[hasPoster]], each read told to `onRead`. */
  private def countingReads(onRead: () => Unit): PosterAnswers = new PosterAnswers {
    def venue(url: String): Answer[Option[PosterHash]] = { onRead(); hasPoster.venue(url) }
    def film(tmdbId: TmdbId): Answer[Seq[PosterHash]]  = { onRead(); hasPoster.film(tmdbId) }
  }

  /** The model's take, standing while the correction asks for the 1968 film's poster alone. */
  private def waitingOnFilmPoster(s: AgreementStage): ResolverDecision = {
    val first = decided(s)
    first.basis shouldBe ResolverDecision.Basis.OwnMatch
    s.wanted.collect { case Question.Poster(q) => q } shouldBe Set(PosterQuestion.Film(TmdbId(1002)))
    first
  }

  /** The model's take stands while TMDB, read through `lookups`, lacks an answer, and is corrected once it has it and the model
   *  re-resolves the family: a new decision object, the same take, nothing filed. */
  private def assertCorrectedOnceAnswered(lookups: (() => Boolean) => IdentityLookups): Unit = {
    var answered = false
    val tmdb = lookups(() => answered)
    val s = stageOf(takingHas, tmdb, new InMemoryAgreementVerdicts, changes = _ => Some(Set.empty), posters = hasPoster, tmdb = Some(tmdb))
    decided(s).basis shouldBe ResolverDecision.Basis.OwnMatch
    answered = true
    assertCorrectedAfterReResolve(s)
  }

  /** The model re-resolves the family the record was filed for: a new decision object, the same take, nothing filed; the stage corrects it to 1002. */
  private def assertCorrectedAfterReResolve(stage: AgreementStage): Unit = {
    val again = model.copy(decisions = model.decisions.map(d => d.copy()(d.trace)))
    val taken = stage.apply(again, listingOf, version = 1).decisions.head
    (taken.basis, taken.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
  }

  private val has = SourceRecord(Film("Lalka", None, Seq("The Doll"), Some(1968), Some(159), Some(Seq("Wojciech Has")), None, None), Map("tmdb" -> "1002"))
  /** IMDb and Wikidata take Has's film; the rest find nothing. */
  private def takingHas = silent ++ Seq(VoterFamily.Imdb, VoterFamily.Wiki).map(family => family -> new HeldFamilyAnswers(family, Map("x" -> has)))
  /** The venue's poster is Has's film's: far from Kawalski's. */
  private val hasPoster = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(far), 1002 -> Seq(near(3))))

  private def stage(families: Map[VoterFamily, FamilyAnswers], posters: PosterAnswers, lookups: FilmTable = table(),
                    listedOn: Option[VoterFamily] = None, changes: AnswerChanges = AnswerChanges.Unknown) =
    AgreementStageFixture(families, lookups, normalizer, IdentityCalibration.resolver, tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts,
      clock = _root_.tools.SpecClock.Pinned, changes = changes, posters = posters, tmdb = Some(lookups), listedOn = listedOn)
  private def decided(s: AgreementStage, version: Long = 1) = s.apply(model, listingOf, version).decisions.head

  "a model take" should "switch to the film the venue poster and more families name, sharing no director with the take" in {
    val taken = decided(stage(takingHas, hasPoster))
    (taken.basis, taken.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    taken.explanation.last should startWith ("corrected from 'Lalka' (2026) by families and poster — ")
    taken.explanation.last should include ("a venue poster matches 'Lalka' (1968) (3 bits), not the take")
    taken.explanation.last should include ("imdb, wiki take 'Lalka' (1968), none the take")
    // the evidence it switched on, as one rule id
    services.identity.DecidedBy.of(taken, taken.members.head) shouldBe "correction:families+poster"
  }

  it should "be read afresh in a few rounds over TMDB's records and searches as keys, each read once, its receipt what it read" in {
    val pipeline = stage(takingHas, hasPoster).pipeline
    val reading  = new CorrectionReading(pipeline.evidence, listedOn = None)
    val source   = new CorrectionKeySource(pipeline.evidence, pipeline.candidates)
    val rounds   = scala.collection.mutable.ArrayBuffer.empty[Seq[HeldAnswers.Key[?]]]
    val (read, holding) = HeldAnswers.rounds[HeldAnswers.SourcedKey[?, CorrectionKeySource], CorrectionKeys.Read] { keys =>
      rounds += keys
      KeySource.read(source)(keys)
    }(reading.correctionOf(_, TmdbId(1001), AgreementEvidence.Cluster("lalka", Seq(listing), 7L), source.families))
    read.value._1.film shouldBe Some(TmdbId(1002))
    // each question read once, the records, searches, posters and families each part reads together read in one round:
    // the take's record (as the venues' and TMDB's lookups hold it), the venue's poster and the take's (with their
    // freshness and the question memory's say), its titles' searches, the record of the film they find, that film's
    // poster, then every family's verdict -- what the correction reads is all keys, none read of the apply directly
    rounds.flatten.distinct shouldBe rounds.flatten
    rounds.map(_.size) shouldBe Seq(2, 6, 2, 2, 3, 5)
    rounds(1).collect { case key: PosterKeys.PosterKey[?] => key } should contain allOf (PosterKeys.Venue(venuePoster), PosterKeys.Film(TmdbId(1001)))
    rounds.last.collect { case CorrectionKeySource.Verdict(_, family) => family }.toSet shouldBe takingHas.keySet
    // its receipt names exactly the lookups it read: those it held and its candidates' own
    val candidates = holding.values.map(_.asMatchable).collect { case films: ClusterCandidates.CandidateFilms => films.reads.keySet }.flatten.toSet
    val lookups    = holding.keySet.collect { case key: HeldLookups.NotedKey[?] => key.dependency.get }
    thePoint {
      read.reads.keySet.collect { case lookup: services.identity.vocabulary.Dependency.Lookup => lookup } shouldBe (lookups ++ candidates)
    }
  }

  it should "stand when the poster alone names another film, or the films share a director (a re-release's record)" in {
    decided(stage(silent, hasPoster)).basis shouldBe ResolverDecision.Basis.OwnMatch
    decided(stage(takingHas, hasPoster, table(hasDirector = "Maciej Kawalski"))).basis shouldBe ResolverDecision.Basis.OwnMatch
  }

  it should "stand unread on a cluster that is an event, not a film: no poster hashed, no family asked" in {
    val handed  = scala.collection.mutable.ArrayBuffer.empty[Set[Question]]
    val concert = listing.copy(rawTitle = "Koncert: Lalka", title = "Koncert: Lalka", cleanTitle = "Koncert: Lalka")
    val s = stageOf(takingHas, table(), new InMemoryAgreementVerdicts, ask = handed += _, posters = new HeldPosters(Map.empty, Map.empty), tmdb = Some(table()))
    s.apply(model, Map(listing.key -> concert).get, 1).decisions.head.basis shouldBe ResolverDecision.Basis.OwnMatch
    (s.wanted, handed.toSeq) shouldBe ((Set.empty, Seq.empty))
  }

  it should "read the other candidates' posters only when the take's own are far from the venue's, and ask the families only then" in {
    val handed  = scala.collection.mutable.ArrayBuffer.empty[Set[Question]]
    // nothing hashed: the venue's poster and the take's are asked for, no other candidate's
    val waiting = stageOf(takingHas, table(), new InMemoryAgreementVerdicts, ask = handed += _, posters = new HeldPosters(Map.empty, Map.empty), tmdb = Some(table()))
    decided(waiting).basis shouldBe ResolverDecision.Basis.OwnMatch
    waiting.wanted.collect { case Question.Poster(q) => q } shouldBe Set(PosterQuestion.Venue(venuePoster), PosterQuestion.Film(TmdbId(1001)))
    // the take's own poster matches the venue's: no veto can stand, nothing more is asked
    val own = stage(takingHas, new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(2)))))
    thePoint {
      decided(own).basis shouldBe ResolverDecision.Basis.OwnMatch
      own.wanted shouldBe empty
    }
  }

  it should "be withdrawn when a poster questions it and its venues' Filmweb programme lists a film it contradicts, switched when both name that film" in {
    def programme(record: SourceRecord, on: java.time.LocalDate = day) = silent + (VoterFamily.Filmweb ->
      new HeldFamilyAnswers(VoterFamily.Filmweb, Map("1174" -> record), programmes = Map(listing.venue -> Seq(Showing("1174", ScreeningDays.of(Seq(on)))))))
    val onFilmweb = SourceRecord(Film("Lalka", None, Nil, Some(1968), None, Some(Seq("Wojciech Has"))))
    // the programme's 1968 "Lalka" is a film TMDB's records here are not (another director): withdrawn, nothing to switch to
    val rybkowski = SourceRecord(Film("Lalka", None, Nil, Some(1968), None, Some(Seq("Jan Rybkowski"))))
    val withdrawn = decided(stage(programme(rybkowski), hasPoster, listedOn = Some(VoterFamily.Filmweb)))
    (withdrawn.basis, withdrawn.film) shouldBe ((ResolverDecision.Basis.Withdrawn, None))
    withdrawn.explanation.last shouldBe "withdrawn 'Lalka' (2026) — filmweb: the venues' Filmweb programmes list 'Lalka' (1968) on their days; " +
      "poster: a venue poster matches 'Lalka' (1968) (3 bits), not the take"
    val switched = decided(stage(programme(onFilmweb), hasPoster, listedOn = Some(VoterFamily.Filmweb)))
    (switched.basis, switched.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    switched.explanation.last should startWith ("corrected from 'Lalka' (2026) by filmweb and poster — ")
    services.identity.DecidedBy.of(withdrawn, withdrawn.members.head) shouldBe "withdrawal:filmweb+poster"
    services.identity.DecidedBy.of(switched, switched.members.head) shouldBe "correction:filmweb+poster"
    // no poster questioning the take: its venues' programme is not asked at all
    val unasked = stage(programme(onFilmweb), new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(1)))), listedOn = Some(VoterFamily.Filmweb))
    decided(unasked).basis shouldBe ResolverDecision.Basis.OwnMatch
    unasked.wanted shouldBe empty
    // a programme listing the take itself, or the film on another day, contradicts nothing
    val kawalski = SourceRecord(Film("Lalka", None, Nil, Some(2026), None, Some(Seq("Maciej Kawalski"))))
    thePoint {
      decided(stage(programme(kawalski), hasPoster, listedOn = Some(VoterFamily.Filmweb))).basis shouldBe ResolverDecision.Basis.OwnMatch
      // (on another day, Filmweb's own take of the title is what joins the poster)
      decided(stage(programme(onFilmweb, day.plusDays(1)), hasPoster, listedOn = Some(VoterFamily.Filmweb))).explanation.last should (
        include ("families: filmweb take") and not include ("programmes list"))
    }
  }

  it should "hand the same decision back while nothing it read is filed again, and decide again once an answer it read is" in {
    val posters = new FilingPosters(shown, Map(1001 -> Seq(far)))
    var filed = Set.empty[String]
    val s = stage(takingHas, posters, changes = _ => Some(filed))
    waitingOnFilmPoster(s)
    // a filing it never read decides nothing again
    posters.filed(1002, Seq(near(3)))
    filed = Set("imdb|title|Something else")
    decided(s, version = 2).basis shouldBe ResolverDecision.Basis.OwnMatch
    // the poster it waited on, filed
    filed = Set("poster|film|1002")
    val second = decided(s, version = 3)
    thePoint {
      second.basis shouldBe ResolverDecision.Basis.Corrected
      decided(s, version = 3) should be theSameInstanceAs second
    }
  }

  it should "decide again once TMDB answers the take's record it could not read, though no family answer was filed" in {
    // UK Chichester's "The Ties That Bind Us" (identity-slice --drift, recording 573): read while the model's own record was
    // a gap, the correction found nothing, was kept as final and stood after the record was filed — until a deploy
    assertCorrectedOnceAnswered(answered => services.identity.WithheldLookups.withholding(table()) {
      case Question.FilmRecord(id) => id == TmdbId(1001) && !answered()
      case _                       => false
    })
  }

  it should "decide again once TMDB answers the title searches whose films a venue poster is read against" in {
    // the same, the record answered but the searches not: no candidate to read the venue poster against, so no veto —
    // the take stood as the model's, kept as final (the 2026-10-22 seed-2 replay of "The Ties That Bind Us")
    assertCorrectedOnceAnswered(answered => services.identity.WithheldLookups.withholding(table()) {
      case Question.Candidate(_) => !answered()
      case _                     => false
    })
  }

  it should "be trusted as stored after a restart, reading no answer, and read at its first apply whatever the budget" in {
    val verdicts = new InMemoryAgreementVerdicts
    def stageOver(posters: PosterAnswers, perApply: Int = AgreementStage.CorrectionsPerApply) =
      // nothing filed since the boot: the stored correction stands unread
      stageOf(takingHas, table(), verdicts, changes = _ => Some(Set.empty), posters = posters, tmdb = Some(table()), correctionsPerApply = perApply)
    decided(stageOver(hasPoster)).basis shouldBe ResolverDecision.Basis.Corrected
    var read = 0
    val counting = countingReads(() => read += 1)
    thePoint {
      decided(stageOver(counting)).basis shouldBe ResolverDecision.Basis.Corrected
      read shouldBe 0
      // a take never read is read with the apply's budget spent: served as the model took it meanwhile, it was corrected
      // at a later apply none of its inputs moved at — a flip (the drift replay's UK "The Ties That Bind Us", run 3656)
      decided(stageOf(takingHas, table(), new InMemoryAgreementVerdicts, posters = hasPoster, tmdb = Some(table()), correctionsPerApply = 0)).basis shouldBe ResolverDecision.Basis.Corrected
    }
  }

  // A restart trusts the stored verdicts as of the boot -- nothing this worker files could move while it was down -- never
  // as of its first apply's version: a TMDB search filed between the boot and the first apply moved what a stored
  // receipt read, and the verdict stood on it unread until full validation's turn came (prod: drift each week in every
  // country). The filing is read at the first apply, and the correction decided again over what the search answers now.
  it should "after a restart, read again at its first apply a stored correction whose search was filed since the boot" in {
    import services.identity.vocabulary.{Dependency, ObservationReads}
    val verdicts = new InMemoryAgreementVerdicts
    val searched = searchesOfCorrection(verdicts)
    val films  = new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 162), FilmTable.F(1002, "Lalka", 1969, "Wojciech Has", 159)), normalizer)
    val now    = documentReads(() => films, new ObservationReads)
    // the boot: version 0; a search filed (its answer moved), then the first apply at the version holding it
    val s = stageOf(takingHas, table(), verdicts, changes = since => Some(if since < 1 then searched.map(_.filing) else Set.empty), posters = hasPoster, tmdb = Some(now))
    decided(s, version = 1)
    val receipt = verdicts.all().flatMap(_.reads).toMap
    searched.foreach { case read @ Dependency.Lookup(_, _, Question.Candidate(query)) =>
      receipt.get(read) shouldBe Some(Dependency.digest(now.candidates(query)))
    case _ => succeed }
  }

  /** A restart over `verdicts`: a new index of what each search read ([[SearchFilings]]), and a stage trusting the
   *  stored corrections, its answers' changes the filings made since the boot -- each as the family store's view files
   *  them: each search that read the document, by its own id. */
  private final class Restarted(verdicts: InMemoryAgreementVerdicts, films: () => FilmTable) {
    import services.identity.vocabulary.{Dependency, ObservationReads}
    val reads   = new ObservationReads
    val asked   = documentReads(films, reads)
    val filings = scala.collection.mutable.ArrayBuffer.empty[(Long, String)]
    var version = 0L
    val index: SearchFilings = new SearchFilings(reads, query => { val _ = asked.candidates(query) }, query => filed(Set(query)))
    val stage: AgreementStage = stageOf(takingHas, table(), verdicts, changes = index.over(since => Some(filings.collect { case (at, id) if at > since => id }.toSet)), posters = hasPoster, tmdb = Some(asked))
    /** A TMDB store document filed: each search that read it, by its own id. */
    def file(document: String): Unit = filed(index.searchesReading(document))
    private def filed(searches: Set[CandidateQuery]): Unit = {
      val read = searches.map(Dependency.searchId).filter(stage.reads)
      if read.nonEmpty then { version += 1; filings ++= read.map(version -> _) }
    }
    def apply(): ResolverDecision = decided(stage, version)
    /** Does every kept receipt's read of `searched` digest as the searches answer now: read again since they moved? */
    def current(searched: Set[CandidateQuery], films: FilmTable): Boolean = {
      val receipt = verdicts.all().flatMap(_.reads).toMap
      searched.forall(query => receipt.get(Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))) ==
        Some(Dependency.digest(films.candidates(query))))
    }
  }
  private def moved(year: Int) = new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 162), FilmTable.F(1002, "Lalka", year, "Wojciech Has", 159)), normalizer)
  /** A correction kept in `verdicts`, and the searches its receipt read. */
  private def searchesOfCorrection(verdicts: InMemoryAgreementVerdicts): Set[services.identity.vocabulary.Dependency.Lookup] = {
    import services.identity.vocabulary.Dependency
    decided(stageOf(takingHas, table(), verdicts, posters = hasPoster, tmdb = Some(table()))).basis shouldBe ResolverDecision.Basis.Corrected
    val searched = verdicts.all().flatMap(_.reads.keys).collect { case read @ Dependency.Lookup(_, _, Question.Candidate(_)) => read }.toSet
    searched should not be empty
    searched
  }

  /** The queries of [[searchesOfCorrection]]. */
  private def correctionKept(verdicts: InMemoryAgreementVerdicts): Set[CandidateQuery] = {
    import services.identity.vocabulary.Dependency
    searchesOfCorrection(verdicts).collect { case Dependency.Lookup(_, _, Question.Candidate(query)) => query }
  }

  // StageWaits.correctionRereads (P3, a budget decides how soon, never what): a stored correction the apply's budget left
  // unread while a search its receipt read answers otherwise since is Pending on that search's re-read; one whose reads
  // answer as they did, or one read afresh, waits on none of them.
  it should "stand unread past the apply's budget Pending on the searches it read that answer otherwise since" in {
    val verdicts = new InMemoryAgreementVerdicts
    val searched = correctionKept(verdicts).map(Question.Candidate(_): Question)
    def outcomeOver(films: FilmTable, changes: AnswerChanges) = {
      val s = stageOf(takingHas, table(), verdicts, changes = changes, posters = hasPoster, tmdb = Some(films), correctionsPerApply = 0)
      s.waits.outcomeOf(decided(s, version = 2))
    }
    outcomeOver(table(), AnswerChanges.Unknown) shouldBe services.identity.measures.TakeOutcome.Taken("tmdb:1002")   // its reads answer as they did
    outcomeOver(moved(1969), _ => Some(Set.empty)) shouldBe services.identity.measures.TakeOutcome.Taken("tmdb:1002") // trusted at the boot, checked
    thePoint {
      outcomeOver(moved(1969), AnswerChanges.Unknown) match {
        case services.identity.measures.TakeOutcome.Pending(awaits) => awaits should contain allElementsOf searched
        case other                                                  => fail(s"not pending on its re-read: $other")
      }
    }
  }

  // R1 (no temporary wrong resolves) over StageWaits.correctionRereads: a correction the apply's budget leaves unread while
  // a search it read answers otherwise since is served as last decided while Pending on its re-read -- its settled film
  // in the worker that settled it (StandingTakes); after a restart, no settled take kept, no film from the stage, held by
  // the projection on the film the site shows (unsettledSinceBoot, BlankHolds) -- never none written over a film
  it should "serve a correction left unread past the apply's budget its settled film while Pending on its re-read, a restart's none held by the projection" in {
    val verdicts = new InMemoryAgreementVerdicts
    var films    = table()
    val tmdb     = new ForwardingIdentityLookups(table()) {
      override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = films.candidates(query)
    }
    // read at its first apply whatever the budget, then left unread by it
    val worker = stageOf(takingHas, table(), verdicts, posters = hasPoster, tmdb = Some(tmdb), correctionsPerApply = 0)
    (decided(worker).basis, decided(worker).film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    films = moved(1969)
    val unread   = decided(worker, version = 2)
    val budgeted = stageOf(takingHas, table(), verdicts, posters = hasPoster, tmdb = Some(tmdb), correctionsPerApply = 0)
    val restarted = decided(budgeted, version = 2)
    thePoint {
      worker.waits.outcomeOf(unread).isPending shouldBe true
      (unread.basis, unread.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
      budgeted.waits.outcomeOf(restarted).isPending shouldBe true
      (restarted.film, budgeted.unsettledSinceBoot(restarted)) shouldBe ((None, true))
    }
  }

  // docs/design/search-filing-ids.md 2.4: a restart's stored receipts are trusted unread, so the index of what each
  // search read never saw theirs asked -- asked once at the first apply, a film below one filed later finds it
  it should "after a restart, a search filed before the first apply, read again the trusted correction naming it, and a film below it filed later" in {
    val verdicts = new InMemoryAgreementVerdicts
    val searched = correctionKept(verdicts)
    var films    = table()
    val world    = new Restarted(verdicts, () => films)
    films = moved(1969)
    searched.foreach(query => world.file(s"q:${services.identity.vocabulary.Dependency.queryId(query)}"))
    // before the first apply the index knows no search: the filing names none. The first apply files every search a
    // stored receipt names, and the next reads them again -- as for a filing the worker before it made unread
    world.apply()
    world.apply()
    world.current(searched, films) shouldBe true
    searched.forall(query => world.reads.tracks(Question.Candidate(query))) shouldBe true
    // the film below the search filed: its filing names the search, by its own id
    films = moved(1970)
    world.file("film:1002")
    world.apply()
    thePoint {
      world.current(searched, films) shouldBe true
    }
  }

  // Prod, 2026-12-01/02 (docs/design/search-filing-ids.md, "The shadow's misses"): the worker before a restart filed a
  // search 7 to 103 s before it stopped, after its last apply; the restart trusted the corrections stored before it, and
  // nothing filed since the boot named the search. Each stood on what the search no longer answered until another
  // search's filing re-read every receipt (the shared id then). The first apply files every search a stored receipt
  // names: read again at the next apply, by its own filing.
  it should "after a restart, read again a stored correction whose search the worker before it filed unread, nothing filed since the boot" in {
    val verdicts = new InMemoryAgreementVerdicts
    val searched = correctionKept(verdicts)
    var films    = table()
    films = moved(1969)   // the worker before: filed after its last apply, then stopped
    val world    = new Restarted(verdicts, () => films)
    world.apply(); world.apply()
    world.current(searched, films) shouldBe true
    // another search filed since: what it moved is still read as it answers
    world.file("q:t:akira")
    world.apply()
    thePoint {
      world.current(searched, films) shouldBe true
    }
  }

  // Identity model convergence run 1641 (2026-10-25): every TMDB search is filed under one id, so a search filed for any
  // other cluster reached every take whose receipt read one, and each was read afresh on every apply — ~700 PL takes an
  // apply against a budget of 200, the backlog never cleared and the drift replay's settle ran out its rounds
  it should "stand when a search was filed elsewhere and the ones it read answer as they did" in {
    val verdicts = new InMemoryAgreementVerdicts
    val filed    = scala.collection.mutable.Set.empty[String]
    var read     = 0
    val counting = countingReads(() => read += 1)
    val s = stageOf(takingHas, table(), verdicts, changes = _ => Some(filed.toSet), posters = counting, tmdb = Some(table()), correctionsPerApply = 0)
    val fresh = stageOf(takingHas, table(), verdicts, posters = hasPoster, tmdb = Some(table()))
    decided(fresh).basis shouldBe ResolverDecision.Basis.Corrected
    verdicts.all().flatMap(_.reads.keys).exists { case services.identity.vocabulary.Dependency.Lookup(_, _, Question.Candidate(_)) => true; case _ => false } shouldBe true   // its receipt names a search
    decided(s, version = 1).basis shouldBe ResolverDecision.Basis.Corrected
    filed += services.identity.vocabulary.Dependency.searchId(services.identity.vocabulary.CandidateQuery.Title("akira"))
    read = 0
    thePoint {
      decided(s, version = 2).basis shouldBe ResolverDecision.Basis.Corrected
      s.backlog shouldBe false
      read shouldBe 0
    }
  }

  // the same run: a question another cluster waited on attempted (the queue's, every round) forgot every take's check,
  // and a correction has no reading again but afresh — so none stood an apply, and the budget never caught up
  it should "stand when a question another cluster waits on was attempted, its own receipt naming no attempt" in {
    val verdicts = new InMemoryAgreementVerdicts
    decided(stageOf(takingHas, table(), verdicts, posters = hasPoster, tmdb = Some(table()))).basis shouldBe ResolverDecision.Basis.Corrected
    val other  = FilmTable.listing(models.KinoMuza, "Akira")
    val both   = ModelResolution.of((model.decisions :+ ResolverDecision(Seq(other.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)())*)
    val listed = Map(listing.key -> listing, other.key -> other).get
    var tried  = false
    val rtOpen = takingHas + (VoterFamily.RottenTomatoes -> new HeldFamilyAnswers(VoterFamily.RottenTomatoes, Map.empty, unanswered = true))
    val s = AgreementStageFixture(rtOpen, table(), normalizer, IdentityCalibration.resolver, tmdbOf = _ => Answer.Known(None), verdicts,
      clock = _root_.tools.SpecClock.Pinned, changes = _ => Some(Set.empty), posters = hasPoster, tmdb = Some(table()), correctionsPerApply = 0,
      attempted = _ => tried)
    s.apply(both, listed, 1).decisions.head.basis shouldBe ResolverDecision.Basis.Corrected
    s.wanted should not be empty   // the other cluster waits on Rotten Tomatoes
    tried = true
    thePoint {
      s.apply(both, listed, 1).decisions.head.basis shouldBe ResolverDecision.Basis.Corrected
      s.backlog shouldBe false
    }
  }

  // US run 563 (2026-10-20): 2,024 model takes against a budget of 200 an apply. The boot read the first few hundred;
  // Burns Court's "NT Live: Hamlet", the 652nd, was served as the model took it — the 2015 relay — and withdrawn only on
  // the next day, when the budget reached it. The drift replay's flip check names the same take (run 3656, US seed 2:
  // withdrawn at a deploy, "inputs unchanged"): a take served as the model took it until its correction is read is an
  // interim take that correction overrides, at an apply where none of its inputs moved.
  private val cumberbatch = FilmTable.F(396227, "National Theatre Live: Hamlet", 2015, "Lyndsey Turner", 204,
    alternatives = Seq("NT Live: Hamlet"), released = Some(java.time.LocalDate.parse("2015-10-15")))
  private val abeysekera  = FilmTable.F(1507580, "National Theatre Live: Hamlet", 2026, "Robert Hastie", 178,
    alternatives = Seq("NT Live: Hamlet"), released = Some(java.time.LocalDate.parse("2026-01-22")))
  private val relayed = new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 162), FilmTable.F(1002, "Lalka", 1968, "Wojciech Has", 159),
    cumberbatch, abeysekera), normalizer)
  private val relay = FilmTable.listing(Multikino, "NT Live: Hamlet", year = Some(2015))
    .copy(screenings = ScreeningDays.of(Seq(java.time.LocalDate.parse("2026-11-24"))), page = Some("https://www.flicks.us/movie/nt-live-hamlet/"))
  /** Has's "Lalka" and the Hamlet relay, two model takes each read against the evidence. */
  private val both = ModelResolution.of((model.decisions :+ ResolverDecision(Seq(relay.key), Some(TmdbId(cumberbatch.id)), 0.17, ResolverDecision.Basis.OwnMatch,
    Seq(s"own match ${cumberbatch.id}"))())*)
  private val bothListed = Map(listing.key -> listing, relay.key -> relay).get
  private def relayStage(verdicts: AgreementVerdicts, perApply: Int) = stageOf(takingHas, relayed, verdicts, posters = hasPoster, tmdb = Some(relayed), correctionsPerApply = perApply)

  it should "read every take never read at its shape at its first apply, past the apply's budget" in {
    val s = relayStage(new InMemoryAgreementVerdicts, perApply = 1)
    s.apply(both, bothListed, 1).decisions.map(_.basis) shouldBe Seq(ResolverDecision.Basis.Corrected, ResolverDecision.Basis.Withdrawn)
    s.backlog shouldBe false
  }

  it should "read the corrections a deploy's rules left stale on the next apply of the same decisions, standing as decided until then" in {
    // the budget spreads a deploy's backfill: each correction decided under the previous rules stands as it was decided —
    // never as the model took it — until an apply's budget reads it again, and the next apply of the same decisions reads
    // on rather than hand back the last one's result
    val verdicts = new InMemoryAgreementVerdicts
    relayStage(verdicts, perApply = Int.MaxValue).apply(both, bothListed, 1)
    verdicts.replace(Set.empty, verdicts.all().map(_.copy(rules = "the previous deploy's")))
    val s = relayStage(verdicts, perApply = 1)
    s.apply(both, bothListed, 1).decisions.map(_.basis) shouldBe Seq(ResolverDecision.Basis.Corrected, ResolverDecision.Basis.Withdrawn)
    s.backlog shouldBe true
    s.apply(both, bothListed, 1).decisions.map(_.basis) shouldBe Seq(ResolverDecision.Basis.Corrected, ResolverDecision.Basis.Withdrawn)
    s.backlog shouldBe false
  }

  it should "read a correction waiting on an answer once that answer is filed, past the apply's budget" in {
    // waiting, it decided nothing, and the take was served as the model took it: left for a later apply's budget, the
    // correction then came at an apply none of its inputs moved at (the drift replay's UK "Cosi Fan Tutte", run 3656)
    val posters = new FilingPosters(shown, Map(1001 -> Seq(far)))
    var filed = Set.empty[String]
    val s = stageOf(takingHas, table(), new InMemoryAgreementVerdicts, changes = _ => Some(filed), posters = posters, tmdb = Some(table()), correctionsPerApply = 0)
    waitingOnFilmPoster(s)
    posters.filed(1002, Seq(near(3)))
    filed = Set("poster|film|1002")
    val taken = decided(s, version = 2)
    (taken.basis, taken.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    s.backlog shouldBe false
  }

  it should "stand as last decided after a deploy, in the whole projection's apply its budget is spent in as in a later one" in {
    // prod UK Chichester Cinema at New Park's "The Ties That Bind Us": every deploy changes the stage's rules, so no stored
    // verdict is current; the boot's whole projection reads afresh only its budget's takes and put the model's 2008 film
    // back, the changed projection's apply 20 s later corrected it to the 2025 film again — 18 flips, one a pod start
    val verdicts = new InMemoryAgreementVerdicts
    def stageOver(perApply: Int) =
      stageOf(takingHas, table(), verdicts, posters = hasPoster, tmdb = Some(table()), correctionsPerApply = perApply)
    decided(stageOver(AgreementStage.CorrectionsPerApply)).basis shouldBe ResolverDecision.Basis.Corrected
    verdicts.replace(Set.empty, verdicts.all().map(_.copy(rules = "the previous deploy's")))
    val deployed = stageOver(0)
    val whole    = decided(deployed, version = 1)    // the boot's whole projection: no take read afresh
    val changed  = decided(stageOver(AgreementStage.CorrectionsPerApply), version = 2)
    thePoint {
      (whole.basis, whole.film) shouldBe ((changed.basis, changed.film))
      (whole.basis, whole.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    }
  }

  // Identity model convergence run 1530 (2026-10-25): the drift replay's deploys handed the stage its verdicts but not its
  // cluster keys. Numbered afresh, a take's key was no longer the one its stored correction is filed under once the
  // counter had moved (a cluster gone, a split), and the boot's budget-spent apply put the model's take back: PL Kino
  // Oaza's "Ktoś całkiem obcy", UK's relays, US "NT Live: Hamlet"
  // and the owner's no-drift goal (docs/design/identity-no-drift.md): a stored verdict is found by its listings, so no
  // key can move a take — a restart that lost its keys, or numbered them otherwise, stands as one that kept them
  it should "stand as last decided after a deploy, whether or not it hands the stage its cluster keys" in {
    val verdicts = new InMemoryAgreementVerdicts
    val keys     = new InMemoryAgreementKeys
    def stageOver(perApply: Int, keyStore: AgreementKeys) =
      AgreementStageFixture(takingHas, table(), normalizer, IdentityCalibration.resolver, tmdbOf = _ => Answer.Known(None), verdicts,
        clock = _root_.tools.SpecClock.Pinned, posters = hasPoster, tmdb = Some(table()), correctionsPerApply = perApply, clusterKeys = new ClusterKeys(keyStore))
    // a cluster sorting before the take's, keyed first, then gone: the take's key is the counter's second
    val before  = FilmTable.listing(Multikino, "Akira")
    val both    = ModelResolution.of((ResolverDecision(Seq(before.key), None, 0.2, ResolverDecision.Basis.BelowThreshold, Nil)() +: model.decisions)*)
    val running = stageOver(AgreementStage.CorrectionsPerApply, keys)
    running.apply(both, Map(before.key -> before, listing.key -> listing).get, 1)
    decided(running).basis shouldBe ResolverDecision.Basis.Corrected
    decided(stageOver(0, keys), version = 1).basis shouldBe ResolverDecision.Basis.Corrected
    // keys numbered afresh: the stored correction is filed under another key, and found by its listings all the same
    decided(stageOver(0, new InMemoryAgreementKeys), version = 1).basis shouldBe ResolverDecision.Basis.Corrected
  }

  // the no-drift principle (docs/design/identity-no-drift.md): a correction is a cache of everything it read — TMDB's
  // records too, not only the families' answers and posters — so a record filed again with other facts decides it again
  it should "be decided again when a TMDB record it read is filed again, as a stage reading it from the start decides it" in {
    var record = table(hasDirector = "Maciej Kawalski")   // Has's film's record crediting the take's director: no correction
    val filed  = scala.collection.mutable.Set.empty[String]
    val lookups = new services.identity.IdentityLookups {
      def hasDetail(l: Listing): Boolean = record.hasDetail(l)
      def detail(l: Listing) = record.detail(l)
      def candidates(q: CandidateQuery) = record.candidates(q)
      def film(id: TmdbId) = record.film(id)
    }
    def stageOver(stored: AgreementVerdicts) = stageOf(takingHas, lookups, stored, posters = hasPoster, tmdb = Some(lookups), changes = _ => Some(filed.toSet))
    val running = stageOver(new InMemoryAgreementVerdicts)
    decided(running).basis shouldBe ResolverDecision.Basis.OwnMatch
    record = table()
    filed += AgreementStage.recordReadId(TmdbId(1002))
    running.reads(AgreementStage.recordReadId(TmdbId(1002))) shouldBe true
    val whole = decided(stageOver(new InMemoryAgreementVerdicts), version = 2)
    thePoint {
      (whole.basis, whole.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
      decided(running, version = 2).basis shouldBe whole.basis
    }
  }

  // prod PL 2026-10-06: Kino Kryterium's poster host times out the worker, so its poster was never hashed and the
  // correction of "Ktoś całkiem obcy" waited on it for ever. A poster given up on is no evidence: the rest is read
  // as for a take a poster questions, and decides only what it decides without the poster.
  private val givenUp = new HeldPosters(Map(venuePoster -> None), Map(1001 -> Seq(far), 1002 -> Seq(near(3))),
    Set(PosterQuestion.Venue(venuePoster)))
  private def listedBy(record: SourceRecord) = silent + (VoterFamily.Filmweb ->
    new HeldFamilyAnswers(VoterFamily.Filmweb, Map("1174" -> record), programmes = Map(listing.venue -> Seq(Showing("1174", ScreeningDays.of(Seq(day)))))))
  private val hasOnFilmweb = SourceRecord(Film("Lalka", None, Nil, Some(1968), None, Some(Seq("Wojciech Has"))))

  "a model take whose venue poster was given up on" should "be read without it: withdrawn on its venues' programme, waiting on nothing" in {
    val rybkowski = SourceRecord(Film("Lalka", None, Nil, Some(1968), None, Some(Seq("Jan Rybkowski"))))
    val s = stage(listedBy(rybkowski), givenUp, listedOn = Some(VoterFamily.Filmweb))
    val taken = decided(s)
    (taken.basis, taken.film) shouldBe ((ResolverDecision.Basis.Withdrawn, None))
    s.wanted.collect { case Question.Poster(q) => q } shouldBe empty
  }

  it should "switch where its programme and the families name one film, the poster counted for nothing" in {
    val families = listedBy(hasOnFilmweb) ++ Seq(VoterFamily.Imdb, VoterFamily.Wiki).map(family => family -> new HeldFamilyAnswers(family, Map("x" -> has)))
    val taken = decided(stage(families, givenUp, listedOn = Some(VoterFamily.Filmweb)))
    (taken.basis, taken.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    taken.explanation.last should (startWith ("corrected from 'Lalka' (2026) by families and filmweb — ") and not include ("poster:"))
  }

  it should "stand where the poster would have been the deciding evidence: the families alone correct nothing" in {
    decided(stage(takingHas, givenUp)).basis shouldBe ResolverDecision.Basis.OwnMatch
  }

  // prod PL 2026-10-06: biletyna.pl's 226 posters, refused by the origin and filed unread, were read as such for good —
  // nothing ever asked a filed poster again, however old, so a route that now reads them never would
  "a model take whose venue poster's answer is stale" should "read it meanwhile, and ask it again" in {
    val unreadVenue = PosterQuestion.Venue(venuePoster)
    val stale = new HeldPosters(Map(venuePoster -> None), Map(1001 -> Seq(far), 1002 -> Seq(near(3))), Set(unreadVenue), Set(unreadVenue))
    val s = stage(takingHas, stale)
    decided(s).basis shouldBe ResolverDecision.Basis.OwnMatch
    s.wanted.collect { case Question.Poster(q) => q } shouldBe Set(unreadVenue)
    // a fresh one is not asked again
    val fresh = stage(takingHas, givenUp)
    decided(fresh)
    thePoint {
      fresh.wanted.collect { case Question.Poster(q) => q } shouldBe empty
    }
  }

  // prod US 2026-10-06: Oriental Theatre Milwaukee's "NT Live: All My Sons" — Milwaukee Film bills the National
  // Theatre's 2026 van Hove relay on 10–11 October, but Flicks links the listing to its 2019 Old Vic page, so it states
  // 2019 and Herrin, and the model took the 2019 record: broadcast seven years before the screenings, while TMDB dates
  // the 2026 record of the same title six months before them.
  private val oldVic  = FilmTable.F(568683, "National Theatre Live: All My Sons", 2019, "Jeremy Herrin", 162,
    alternatives = Seq("NT Live: All My Sons"), released = Some(java.time.LocalDate.parse("2019-05-14")))
  private val vanHove = FilmTable.F(1620001, "National Theatre Live: All My Sons", 2026, "Ivo van Hove", 172,
    alternatives = Seq("NT Live: All My Sons"), released = Some(java.time.LocalDate.parse("2026-04-16")))
  private val flicksPage = Some("https://www.flicks.us/movie/nt-live-all-my-sons/")
  private def relayTake(title: String = "NT Live: All My Sons", on: Seq[String] = Seq("2026-10-10", "2026-10-11"),
                        records: Seq[FilmTable.F] = Seq(oldVic, vanHove), page: Option[String] = flicksPage,
                        film: Int = oldVic.id, director: Option[String] = Some("Jeremy Herrin"), year: Option[Int] = Some(2019)) = {
    val relay = FilmTable.listing(Multikino, title, year = year, director = director)
      .copy(screenings = ScreeningDays.of(on.map(java.time.LocalDate.parse)), page = page)
    val taken = ModelResolution.of(ResolverDecision(Seq(relay.key), Some(TmdbId(film)), 0.39, ResolverDecision.Basis.OwnMatch, Seq(s"own match $film"))())
    stage(silent, PosterAnswers.Silent, new FilmTable(records, normalizer)).apply(taken, Map(relay.key -> relay).get, 1).decisions.head
  }

  "a stage relay's take" should "be withdrawn when TMDB dates it years before the screenings and a record of its title months before them" in {
    val taken = relayTake()
    (taken.basis, taken.film) shouldBe ((ResolverDecision.Basis.Withdrawn, None))
    taken.explanation.last shouldBe "withdrawn 'National Theatre Live: All My Sons' (2019) — relay: it screens from 2026-10-10, " +
      "over a year after its record was broadcast (2019-05-14), and 'National Theatre Live: All My Sons' (2026) was broadcast 2026-04-16"
  }

  it should "stand as an encore with no newer record of its title, in its own broadcast's run, or as its title dates it" in {
    relayTake(records = Seq(oldVic)).basis shouldBe ResolverDecision.Basis.OwnMatch
    relayTake(on = Seq("2019-06-01")).basis shouldBe ResolverDecision.Basis.OwnMatch
    relayTake(title = "NT Live: All My Sons (2019)").basis shouldBe ResolverDecision.Basis.OwnMatch
    // a film billing no house is no relay
    relayTake(title = "All My Sons").basis shouldBe ResolverDecision.Basis.OwnMatch
  }

  // prod US 2026-10-06, Burns Court Cinemas Sarasota: "NT Live: Hamlet" opens 24 November 2026 as the National Theatre's
  // 2026 Abeysekera broadcast on the venue's own page; Flicks links it to Cumberbatch's 2015 page
  it should "be withdrawn for Cumberbatch's 2015 Hamlet a venue screens as the 2026 broadcast" in {
    val cumberbatch = FilmTable.F(396227, "National Theatre Live: Hamlet", 2015, "Lyndsey Turner", 204,
      alternatives = Seq("NT Live: Hamlet"), released = Some(java.time.LocalDate.parse("2015-10-15")))
    val abeysekera  = FilmTable.F(1507580, "National Theatre Live: Hamlet", 2026, "Robert Hastie", 178,
      alternatives = Seq("NT Live: Hamlet"), released = Some(java.time.LocalDate.parse("2026-01-22")))
    relayTake(title = "NT Live: Hamlet", on = Seq("2026-11-24", "2026-11-28", "2026-12-02"), records = Seq(cumberbatch, abeysekera),
      film = cumberbatch.id, director = None, year = Some(2015), page = Some("https://www.flicks.us/movie/nt-live-hamlet/")).basis shouldBe
      ResolverDecision.Basis.Withdrawn
  }

  it should "stand where the venue's own facts, not a listings site's catalogue entry, name the record's year or director" in {
    relayTake(page = None).basis shouldBe ResolverDecision.Basis.OwnMatch
    relayTake(page = None, year = None).basis shouldBe ResolverDecision.Basis.OwnMatch
    relayTake(page = None, year = None, director = None).basis shouldBe ResolverDecision.Basis.Withdrawn
  }

  // prod US 2026-10-06: Camelot Theatres Palm Springs' Hitchcock retrospective shows "Stage Fright" (1950) on 13 November;
  // TMDB dates another "Stage Fright" in April 2026. "Stage" is a house's word, but the title bills no house's relay.
  "a film whose title holds a house's word" should "never be read as a superseded relay" in {
    val hitchcock = FilmTable.F(1978, "Stage Fright", 1950, "Alfred Hitchcock", 110, released = Some(java.time.LocalDate.parse("1950-02-23")))
    val gofnung   = FilmTable.F(1673983, "Stage Fright", 2026, "Dean Gofnung", 90, released = Some(java.time.LocalDate.parse("2026-04-17")))
    relayTake(title = "Stage Fright", on = Seq("2026-11-13"), records = Seq(hitchcock, gofnung), film = hitchcock.id,
      director = Some("Alfred Hitchcock"), year = Some(1950), page = Some("https://www.flicks.us/movie/stage-fright/")).basis shouldBe
      ResolverDecision.Basis.OwnMatch
  }

  "Correction.decide" should "withdraw on the programme alone, switch only where two kinds name one film apart from the take" in {
    import Correction.{Against, Outcome}
    val apart = (_: TmdbId) => DirectorOverlap.Apart
    val programme = Against(Correction.Filmweb, None, "p")
    val poster    = Against(Correction.Poster, Some(TmdbId(7)), "q")
    val families  = Against(Correction.Families, Some(TmdbId(7)), "f")
    Correction.decide("m", Seq(programme), apart).map(_.film) shouldBe Some(None)
    Correction.decide("m", Seq(poster), apart) shouldBe None
    Correction.decide("m", Seq(families), apart) shouldBe None
    Correction.decide("m", Seq(poster, families), apart) shouldBe Some(Outcome(Some(TmdbId(7)), "corrected from m by families and poster — poster: q; families: f"))
    Correction.decide("m", Seq(poster, families), _ => DirectorOverlap.Shared) shouldBe None
    Correction.decide("m", Seq(poster, families), _ => DirectorOverlap.Unknown) shouldBe None
    Correction.decide("m", Seq(programme.copy(film = Some(TmdbId(7))), poster), apart).flatMap(_.film) shouldBe Some(TmdbId(7))
    Correction.decide("m", Seq(programme.copy(film = Some(TmdbId(7))), poster), _ => DirectorOverlap.Shared).map(_.film) shouldBe Some(None)
    Correction.decide("m", Seq(poster, families.copy(film = Some(TmdbId(8)))), apart) shouldBe None
  }

  it should "count a contradiction only by the year or another director, never by a fact missing" in {
    val kawalski = Film("Lalka", None, Nil, Some(2026), None, Some(Seq("Maciej Kawalski")))
    Correction.contradicts(kawalski.copy(year = Some(1968), directors = None), kawalski) shouldBe true
    Correction.contradicts(kawalski.copy(directors = Some(Seq("Wojciech Has"))), kawalski) shouldBe true
    Correction.contradicts(kawalski.copy(year = Some(2025), directors = Some(Seq("Maciej Kawalski"))), kawalski) shouldBe false
    Correction.contradicts(kawalski.copy(year = None, directors = None), kawalski) shouldBe false
    Correction.shareDirector(Seq("Simona Risi"), Seq("Simona Lina Risi")) shouldBe DirectorOverlap.Shared
    Correction.shareDirector(Seq("Tobe Hooper"), Seq("David Blue Garcia")) shouldBe DirectorOverlap.Apart
    Correction.shareDirector(Nil, Seq("David Blue Garcia")) shouldBe DirectorOverlap.Unknown
  }

  "a correction's rule id" should "name the evidence its line rests on: the kinds, a relay superseded, a broadcast" in {
    // a title of its own holding the line's dash
    Correction.ruleOf(Correction.Outcome(None, "withdrawn 'Opera — Tosca' (2018) — relay: a newer record of its title aired 2026-09-12")) shouldBe
      "withdrawal:relay"
    Correction.ruleOf(Correction.Outcome(None, "withdrawn 'Tosca' (2018) — relay: a newer record of its title aired 2026-09-12")) shouldBe
      "withdrawal:relay"
    Correction.ruleOf(Correction.Outcome(Some(TmdbId(7)), "corrected from 'Manon' (1949) — screens on the day 'Manon' (2026) was broadcast")) shouldBe
      "correction:broadcast"
  }

  // The one settle rule holds for a correction: one waiting on a family's question that was attempted and not answered is
  // decided on what it has, the family left out as no verdict and asked still — and read again once it answers.
  it should "settle a correction waiting on a family once its question was attempted, and read it again once the family answers" in {
    var (rtAnswered, rtFailed) = (false, false)
    val rt = new LateFamilyAnswers(VoterFamily.RottenTomatoes, Map("x" -> has), answering = rtAnswered)
    var filed = Set.empty[String]
    val s = AgreementStageFixture(takingHas + (VoterFamily.RottenTomatoes -> rt), table(), normalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts, clock = _root_.tools.SpecClock.Pinned, changes = _ => Some(filed),
      posters = hasPoster, tmdb = Some(table()), attempted = { case Question.Family(VoterFamily.RottenTomatoes, _) => rtFailed; case _ => false })
    decided(s).basis shouldBe ResolverDecision.Basis.OwnMatch            // waiting on RT, never asked
    rtFailed = true
    val settled = decided(s)                                             // asked and failed, nothing filed: decided on what it has
    (settled.basis, settled.film) shouldBe ((ResolverDecision.Basis.Corrected, Some(TmdbId(1002))))
    settled.explanation.last should include ("imdb, wiki take 'Lalka' (1968)")
    val rtAsked = s.wanted.collect { case q @ Question.Family(VoterFamily.RottenTomatoes, _) => q }
    rtAsked should not be empty                                          // asked still
    s.waits.waitingOn(settled).settled shouldBe true
    rtAnswered = true
    filed = rtAsked.flatMap(_.id)
    thePoint {
      decided(s, version = 2).explanation.last should include ("imdb, rt, wiki take 'Lalka' (1968)")
    }
  }

  // A correction's waits are read at one shape of its take, as its verdict is: kept by the take's key alone, a reshaped
  // take its budget left unread went on asking, and being reported waiting on, what the old shape waited on. A reshaped
  // take is read at its first apply now, whatever another take spent of the budget: its waits are its new shape's.
  it should "read a reshaped take at its first apply, though another take spent the budget, waiting on its new shape's questions" in {
    val rt = new HeldFamilyAnswers(VoterFamily.RottenTomatoes, Map("x" -> has), unanswered = true)
    val s = stageOf(takingHas + (VoterFamily.RottenTomatoes -> rt), table(), new InMemoryAgreementVerdicts, posters = hasPoster, tmdb = Some(table()), correctionsPerApply = 1)
    val waited = decided(s)
    s.waits.waitingOn(waited).questions.collect { case q @ Question.Family(VoterFamily.RottenTomatoes, _) => q } should not be empty
    // a scrape adds a listing to the take, and another take, first in content order, is met in the same apply
    val joined  = FilmTable.listing(Multikino, "Lalka", year = Some(2026)).copy(screenings = ScreeningDays.of(Seq(day)))
    val other   = FilmTable.listing(Multikino, "Klondike").copy(screenings = ScreeningDays.of(Seq(day)))
    val reshape = ModelResolution.of(ResolverDecision(Seq(other.key), Some(TmdbId(1001)), 0.9, ResolverDecision.Basis.OwnMatch, Seq("own match 1001"))(),
      ResolverDecision(Seq(listing.key, joined.key), Some(TmdbId(1001)), 0.9, ResolverDecision.Basis.OwnMatch, Seq("own match 1001"))())
    val byKey   = Map(listing.key -> listing, joined.key -> joined, other.key -> other)
    val decisions = s.apply(reshape, byKey.get, version = 2).decisions
    val reshaped = decisions.find(_.members.contains(joined.key)).get
    thePoint {
      s.backlog shouldBe false                                             // no take left for a later apply
      s.waits.waitingOn(reshaped).questions.collect { case q @ Question.Family(VoterFamily.RottenTomatoes, _) => q } should not be empty
    }
  }

  /** `inner`'s searches (the rest [[table]]'s), each read as the TMDB store's documents: its own (`q:<id>`), then each
   *  hit's film (`film:<id>`), filed with `reads` as the store's lookups file them. */
  private def documentReads(inner: () => FilmTable, reads: services.identity.vocabulary.ObservationReads): IdentityLookups =
    new SearchDocumentReads(new ForwardingIdentityLookups(table()) {
      override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = inner().candidates(query)
    }, reads, query => s"q:${services.identity.vocabulary.Dependency.queryId(query)}", film => s"film:$film")
}
