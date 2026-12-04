package services.identity.agreement

import scala.collection.mutable

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}

/** The agreement decisions that change the stage's state -- a cluster's verdict ([[ClusterVerdicts.decided]]) and a
 *  model take's correction ([[CorrectionRounds.decided]]) -- decided in rounds over what they read: each read once
 *  however many rounds they take, and what they change returned as a value, none of it made by the decision itself, so
 *  no round spends a budget or asks inline twice. */
class DecisionRoundsSpec extends AnyFlatSpec with Matchers {
  private val gap = Question.Family(VoterFamily.Filmweb, "title|dyrygent")

  /** `decide` over `answers`, each key read of them once, in rounds: what it came to, and the keys read in order. */
  private def rounds[K <: HeldAnswers.Key[?], R](answers: PartialFunction[K, Any])(decide: HeldAnswers => R): (R, Seq[K]) = {
    val read = mutable.ArrayBuffer.empty[K]
    val decided = HeldAnswers.decided[K, R] { key => read += key; answers(key) }(decide)
    (decided, read.toSeq)
  }

  private def cluster(found: Option[StoredVerdict] = None, kept: Option[ClusterWait] = None, backfillLeft: Boolean = true) =
    ClusterVerdicts.Cluster("7", Nil, 42L, found, kept, "rules-now", version = 3L, answersVersion = 3L, thisYear = 2026,
      validates = false, backfillLeft = backfillLeft)

  /** How the verdicts here weigh: neither TMDB's vote nor a fill met -- each of these decisions ends before it weighs. */
  private val weighing = ClusterVerdicts.Weighing(Seq(VoterFamily.Filmweb), _ => fail("no vote read"), (_, _) => fail("no fill read"))

  "A cluster's verdict decided under other rules" should "stand as found once the backfill budget is spent, asking it once" in {
    val found = StoredVerdict("7", 42L, Map.empty, None, rules = "rules-then")
    val (outcome, read) = rounds[VerdictKey[?], ClusterVerdicts.Outcome] { case ReceiptKeys.Unreached => Set(gap) }(
      ClusterVerdicts.decided(_, cluster(Some(found), backfillLeft = false), weighing))
    outcome shouldBe ClusterVerdicts.Outcome(Some(found), ClusterVerdicts.Changes(asked = Set(gap), backfill = true))
    read shouldBe Seq(ReceiptKeys.Unreached)
  }

  "A cluster met in a new shape" should "have its families asked inline once, over every round its decision takes, their verdicts read again after it, and wait on what is left" in {
    val unknown = Noted[Answer[FamilyVerdict]](Answer.Unknown, asked = Set(gap))
    val (outcome, read) = rounds[HeldAnswers.Key[?], ClusterVerdicts.Outcome] {
      case ResolveKeys.Verdict(VoterFamily.Filmweb) => unknown
      case ResolveKeys.NewShape                   => true
      case InlineAsker.Asked(0, next) if next == Set(gap) => true
      case HeldAnswers.AfterRound(ResolveKeys.Verdict(VoterFamily.Filmweb), 1) => unknown   // asked, not answered
      case HeldAnswers.AfterRound(HeldAnswers.AllTried(gaps), 1) if gaps == Set(gap) => false   // the memory's say, read after the ask
    }(ClusterVerdicts.decided(_, cluster(), weighing))
    read shouldBe Seq(ResolveKeys.Verdict(VoterFamily.Filmweb), ResolveKeys.NewShape, InlineAsker.Asked(0, Set(gap)),
      HeldAnswers.AfterRound(ResolveKeys.Verdict(VoterFamily.Filmweb), 1), HeldAnswers.AfterRound(HeldAnswers.AllTried(Set(gap)), 1))
    outcome shouldBe ClusterVerdicts.Outcome(None, ClusterVerdicts.Changes(asked = Set(gap), resolves = 1,
      waiting = Some(Some(ClusterWait(42L, Set(gap))))))
  }

  private def take(found: Option[StoredVerdict], freshLeft: Boolean) =
    CorrectionRounds.ModelTake("correction|7", 42L, found, None, "rules-now", freshLeft)

  "A model take's correction" should "stand as last decided once the budget of fresh reads is spent, reading nothing" in {
    val standing = StoredCorrection(Some(550), Some("switched"), waiting = false)
    val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = false), _ => fail("not read afresh")))
    outcome shouldBe CorrectionRounds.Outcome(Some(standing), spendsFresh = true)
    read shouldBe empty
  }

  it should "be read afresh while the budget lasts, the correction to store returned, the budget spent by its orchestrator" in {
    val standing = StoredCorrection(Some(550), Some("switched"), waiting = false)
    val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))
    val afresh   = StoredCorrection(None, None, waiting = false)
    val first: CorrectionKeys.Read = Noted((afresh, None))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = true), _ => first))
    read shouldBe empty
    outcome shouldBe CorrectionRounds.Outcome(Some(afresh), spendsFresh = true, afresh = Some(CorrectionFiling(afresh, Map.empty, None)))
  }

  it should "stand as stored, waiting, while its wait's gaps are untried: the gaps one key, read in one round" in {
    val waiting = StoredCorrection(Some(550), Some("switched"), waiting = true)
    val found   = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-now", correction = Some(waiting))
    val gaps    = Set[Question](gap, Question.Family(VoterFamily.Imdb, "title|dyrygent"))
    val (outcome, read) = rounds[HeldAnswers.Key[?], CorrectionRounds.Outcome] {
      case HeldAnswers.AllTried(`gaps`) => false
      case CorrectionKeys.Clean         => true
    }(CorrectionRounds.decided(_, take(Some(found), freshLeft = true).copy(waiting = Some(ClusterWait(42L, gaps))), _ => fail("not read afresh")))
    outcome shouldBe CorrectionRounds.Outcome(Some(waiting))
    // a key for the set, not one a question: every quiet tick asks it of each waiting take
    read shouldBe Seq(HeldAnswers.AllTried(gaps), CorrectionKeys.Clean)
  }

  // DE mirror 2026-12-03 (AgreementSearchFilingCost): a quiet tick allocated 26 MB before the productions were read in
  // rounds, 92 MB after -- each title search and record its own round, and every round parsing again every hit before it
  // for a house's banner (Broadcast.billsAProduction): half the tick. A family's searches are a round, then its records one,
  // each title parsed once a decision. DE 2026-12-04: a round a family still re-ran a take's broadcast join over every family
  // before it -- every family's searches are one round, then all their records one.
  private val works    = Seq("Aida", "Tosca", "Carmen", "Macbeth", "Otello", "Turandot", "Rigoletto", "Nabucco")
  private val houses   = Seq("The Metropolitan Opera", "Royal Opera House")
  private val families = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes, VoterFamily.Metacritic)
  private val produced: Map[VoterFamily, FamilyAnswers] = families.map(family => family -> new HeldFamilyAnswers(family,
    (for (house <- houses; work <- works) yield s"$house-$work" -> SourceRecord(
      services.identity.measures.Film(s"$house: $work", None, Nil, Some(2026), None, None, None, None))).toMap)).toMap
  private val queries = for (house <- houses; work <- works) yield s"$house: $work"

  /** The productions `queries` find among `produced`, decided in rounds: what it came to, and how many rounds it read. */
  private def productions(): (AgreementCandidates.Productions, Int) = {
    var rounds = 0
    val bills  = AgreementCandidates.billedOnce()
    val (found, _) = HeldAnswers.rounds[FamilyKeys.FamilyKey[?], AgreementCandidates.Productions] { keys =>
      rounds += 1; keys.map(key => key.readFrom(produced(key.family)))
    }(held => AgreementCandidates.productionsIn(queries, families, new FamilyKeys.Held(_, held), mutable.Set.empty, None, bills))
    (found, rounds)
  }

  "A cluster's house productions" should "be read in two rounds, every family's searches then all their records, within the rounds' allocation budget" in {
    val bytes = tools.costs.AllocationMeter.median()(productions())
    info(tools.costs.PerformanceBudgets.AgreementProductionRounds.render(bytes))
    val (found, rounds) = productions()
    found.films.map(_.title).distinct.sorted shouldBe queries.sorted
    found.gaps shouldBe empty
    rounds shouldBe 2
    tools.costs.PerformanceBudgets.AgreementProductionRounds.check(bytes)
  }

  // stage 4b's fold of the inline ask into the correction's own rounds: before, the ask read the whole correction again
  // of its source -- TMDB's records, the posters, the candidates -- though an ask asks only the families
  "A model take's correction met in a new shape" should "ask inline in its own rounds, reading again after each only what an ask can change" in {
    val record  = HeldLookups.Record(Dependency.Via.Tmdb, 550)
    val verdict = CorrectionKeySource.Verdict(Nil, VoterFamily.Filmweb)
    // the reading: TMDB's record of the take, then Filmweb's verdict -- waiting on its search while that is unknown
    def reading(held: HeldAnswers): CorrectionKeys.Read = {
      held(record)
      val waiting = held(verdict).value == Answer.Unknown
      Noted((StoredCorrection(None, None, waiting), Option.when(waiting)(Set[Question](gap))))
    }
    val (outcome, read) = rounds[HeldAnswers.Key[?], CorrectionRounds.Outcome] {
      case `record`                                                => Answer.Known(None)
      case `verdict`                                               => Noted[Answer[FamilyVerdict]](Answer.Unknown)
      case HeldAnswers.Tried(`gap`)                                => false
      case CorrectionKeys.NewShape                                 => true
      case InlineAsker.Asked(0, next) if next == Set(gap)          => true
      case HeldAnswers.AfterRound(`verdict`, 1)                    => Noted[Answer[FamilyVerdict]](Answer.Unknown)
      case HeldAnswers.AfterRound(HeldAnswers.Tried(`gap`), 1)     => true   // asked, not answered: nothing left to ask
    }(CorrectionRounds.decided(_, take(None, freshLeft = true), reading))
    // TMDB's record read once; the families' verdict and the memory's say read again after the round, the ask made once
    read shouldBe Seq(record, verdict, HeldAnswers.Tried(gap), CorrectionKeys.NewShape, InlineAsker.Asked(0, Set(gap)),
      HeldAnswers.AfterRound(verdict, 1), HeldAnswers.AfterRound(HeldAnswers.Tried(gap), 1))
    val waiting = StoredCorrection(None, None, waiting = true)
    outcome shouldBe CorrectionRounds.Outcome(Some(waiting), afresh = Some(CorrectionFiling(waiting, Map.empty, Some(ClusterWait(42L, Set(gap))))))
  }

  // stage 4b: a take's venue poster distances read the cluster's candidates and their TMDB records as keys of the posters'
  // rounds -- before, through the tracked lookups inside those rounds, each record read on first use
  "A take's venue poster distances" should "read the cluster's candidates and their records as keys, the records in one round" in {
    val url        = "https://kino.example/lalka.jpg"
    val shown      = services.identity.vocabulary.PosterHash(0x5a5a5a5a5a5aL)
    val far        = services.identity.vocabulary.PosterHash(-1L)
    val listing    = services.identity.FilmTable.listing(models.KinoMuza, "Lalka").copy(poster = Some(url))
    val cluster    = AgreementEvidence.Cluster("7", Seq(listing), 42L)
    val venue      = services.identity.vocabulary.PosterQuestion.Venue(url)
    def film(id: Int) = services.identity.vocabulary.PosterQuestion.Film(id)
    def posterKeys(question: services.identity.vocabulary.PosterQuestion, answer: PosterKeys.PosterKey[?]) =
      Seq(answer, PosterKeys.Fresh(question), HeldAnswers.Attempted(Question.Poster(question)))
    val records    = Seq(1001, 1002).map(HeldLookups.Record(Dependency.Via.Tmdb, _))
    val ((distances, asked), read) = rounds[HeldAnswers.Key[?], (Answer[Seq[Map[Int, Option[Int]]]], Set[Question])] {
      case PosterKeys.Venue(`url`)                    => Answer.Known(Some(shown))
      case PosterKeys.Film(1001)                      => Answer.Known(Seq(shown))
      case PosterKeys.Film(1002)                      => Answer.Known(Seq(far))
      case PosterKeys.Fresh(_)                        => true
      case HeldAnswers.Attempted(_)                   => false
      case CorrectionKeySource.Candidates(`cluster`)  => ClusterCandidates.CandidateFilms(42L, Seq(1001, 1002), None, Map.empty)
      case HeldLookups.Record(Dependency.Via.Tmdb, _) => Answer.Known(None)
    }(held => PosterReading.distancesOver(held, hasTmdb = true, Seq(listing), also = None)(held(CorrectionKeySource.Candidates(cluster)).films))
    read shouldBe posterKeys(venue, PosterKeys.Venue(url)) ++ Seq(CorrectionKeySource.Candidates(cluster)) ++ records ++
      posterKeys(film(1001), PosterKeys.Film(1001)) ++ posterKeys(film(1002), PosterKeys.Film(1002))
    asked shouldBe empty
    distances shouldBe Answer.Known(Seq(Map(1001 -> Some(0), 1002 -> Some(shown.distance(far)))))
  }

  // stage 4b step 10: a take is decided in rounds over its keys -- TMDB's find of the fill's (or the agreed film's) IMDb
  // id and the record the poster vote names among them -- before, read live through the stage's evidence and its tracked
  // lookups, outside any round
  private val find = Question.Find("tt0062982")

  "A take's agreed or filled film" should "read TMDB's find of its IMDb id as a key, then the question memory's say while it is not answered" in {
    val ((film, finding), read) = rounds[HeldAnswers.Key[?], (Answer[Option[Int]], Set[Question])] {
      case HeldAnswers.Found("tt0062982") => Answer.Unknown
      case HeldAnswers.Attempted(`find`)  => true
    } { held =>
      val finding = mutable.Set.empty[Question]
      (AgreementEvidence.filmNamed(held)(None, Some("tt0062982"), finding), finding.toSet)
    }
    read shouldBe Seq(HeldAnswers.Found("tt0062982"), HeldAnswers.Attempted(find))
    (film, finding) shouldBe ((Answer.Failed, Set(find)))   // attempted and not answered: decided on as naming none
  }

  it should "read nothing where its record names its TMDB id" in {
    val (film, read) = rounds[HeldAnswers.Key[?], Answer[Option[Int]]](PartialFunction.empty)(
      AgreementEvidence.filmNamed(_)(Some(1002), Some("tt0062982"), mutable.Set.empty))
    (film, read) shouldBe ((Answer.Known(Some(1002)), Nil))
  }

  "A take's poster vote" should "name the film it takes by TMDB's record as a key of its take's rounds" in {
    val record   = HeldLookups.Record(Dependency.Via.Tmdb, 1001)
    val lalka    = services.identity.measures.Film("Lalka", None, Nil, Some(2026), None, None, None, None)
    val decision = services.identity.measures.ResolverDecision(Nil, None, 0.5, services.identity.measures.ResolverDecision.Basis.BelowThreshold, Nil)()
    val distances: Answer[Seq[Map[Int, Option[Int]]]] = Answer.Known(Seq(Map(1001 -> Some(2), 1002 -> Some(40))))
    val (voted, read) = rounds[HeldAnswers.Key[?], Option[services.identity.measures.ResolverDecision]] {
      case `record` => Answer.Known(Some(lalka))
    }(new PosterVoteTake(hasTmdb = true).voted(decision, distances, _))
    read shouldBe Seq(record)
    voted.map(v => (v.film, v.explanation.last)) shouldBe
      Some((Some(1001), "the venue's poster matches 'Lalka' (2026) (2 bits), no other candidate's within " + services.identity.measures.PosterEvidence.VoteBits))
  }

  // stage 4b: the synopsis a take is screened by is read in the take's rounds -- the venue pages, the cluster's
  // candidates, their descriptions, the film's cast and the records, each a round at once; before, through the stage's
  // evidence and tracked lookups, each read on first use, outside any round
  "A take's venue synopsis" should "read its pages, candidates, descriptions, cast and records as keys of its take's rounds" in {
    import BintiSynopsisCase.{migom, overviews, shamte}
    val listing = services.identity.FilmTable.listing(models.KinoMuza, "Binti")
    val cluster = AgreementEvidence.Cluster("7", Seq(listing), 42L)
    def described(film: Int) = Answer.Known(overviews.get(film).map(text => services.identity.vocabulary.ProseWords.ofDescription(Seq(text))))
    val tmdb = Dependency.Via.Tmdb
    val (refused, read) = rounds[HeldAnswers.Key[?], Option[String]] {
      case HeldLookups.Page(Dependency.Via.Venues, `listing`) =>
        Answer.Known(Some(services.identity.vocabulary.DetailFacts(None, Nil, None, None, synopsis = Some(BintiSynopsisCase.page))))
      case HeldLookups.Overview(`tmdb`, film)          => described(film)
      case CorrectionKeySource.Candidates(`cluster`)   => ClusterCandidates.CandidateFilms(42L, Seq(855156, 577285), None, Map.empty)
      case HeldLookups.Cast(`tmdb`, 855156)            => Answer.Known(None)
      case HeldLookups.Record(`tmdb`, film)            => Answer.Known(Map(855156 -> shamte, 577285 -> migom).get(film))
    }(new VenueText(hasTmdb = true).synopsisAgainst(_, cluster, 855156))
    read shouldBe Seq(HeldLookups.Page(Dependency.Via.Venues, listing), HeldLookups.Overview(tmdb, 855156), CorrectionKeySource.Candidates(cluster),
      HeldLookups.Overview(tmdb, 577285), HeldLookups.Cast(tmdb, 855156), HeldLookups.Record(tmdb, 855156), HeldLookups.Record(tmdb, 577285))
    refused shouldBe Some("no agreement on 'Binti' (2021): the venue's synopsis names 2 words of 'Binti' (2019)'s TMDB description and none of its own")
  }

  // stage 4b step 11 (DE 2026-12-04): each key a later part of a take reads re-ran the whole take, and every part before it
  // -- the agreed take, the poster vote, the broadcast join -- a quiet tick's rounds 1.02 -> 1.29 a take, its allocation
  // 22.7 -> 38 MB; memoised a part a take, 27.1 MB, the catalogue's linked ids still a round of the take each. A part is
  // decided in rounds of its own ([[HeldAnswers.apart]]): what it reads is read for it alone, no part before it decided again.
  "A part of a decision decided apart" should "read its keys in rounds of its own, the decision around it decided once more, its keys held after it" in {
    var decisions, parts = 0
    def found(held: HeldAnswers, imdb: String) = held(HeldAnswers.Found(imdb)).answered.flatten.getOrElse(0)
    val (sum, read) = rounds[HeldAnswers.Key[?], Int] { case HeldAnswers.Found(imdb) => Answer.Known(Some(imdb.drop(2).toInt)) } { held =>
      decisions += 1
      val first = found(held, "tt1")
      val HeldAnswers.Apart(part, after) = held.apart { its => parts += 1; found(its, "tt2") + found(its, "tt3") }
      first + part + found(after, "tt2")
    }
    (sum, read) shouldBe ((8, Seq(HeldAnswers.Found("tt1"), HeldAnswers.Found("tt2"), HeldAnswers.Found("tt3"))))
    decisions shouldBe 2   // the round tt1 ended, then the one it decided in: the part's keys ended none
    parts shouldBe 3       // its own rounds: tt2, tt3, then decided
  }

  it should "hand a round its decision ends after it the part's reads, read again in no later round" in {
    var decisions, parts = 0
    def found(held: HeldAnswers, imdb: String) = held(HeldAnswers.Found(imdb)).answered.flatten.getOrElse(0)
    val (sum, read) = rounds[HeldAnswers.Key[?], Int] { case HeldAnswers.Found(imdb) => Answer.Known(Some(imdb.drop(2).toInt)) } { held =>
      decisions += 1
      val HeldAnswers.Apart(part, after) = held.apart { its => parts += 1; found(its, "tt2") + found(its, "tt3") }
      part + found(after, "tt4")
    }
    (sum, read) shouldBe ((9, Seq(HeldAnswers.Found("tt2"), HeldAnswers.Found("tt3"), HeldAnswers.Found("tt4"))))
    decisions shouldBe 2   // the round tt4 ended, then the one it decided in
    parts shouldBe 4       // tt2, tt3, decided; then decided at once over what the round ended holding
  }

  "A take's catalogue" should "read the ids its venue page links, their films and the record they name in rounds of its own, its take decided once" in {
    val page     = "https://kino.example/fantasy"
    val listing  = services.identity.FilmTable.listing(models.Multikino, "Fantasy", Some(2025)).copy(page = Some(page))
    val fantasy  = services.identity.vocabulary.CatalogueId("webedia", "325279")
    val item     = SourceRecord(services.identity.measures.Film("Fantasy", None, Nil, Some(2025), None, Some(Seq("Kukla Kesting")), None),
      Map("wikidata" -> "Q135441923", "tmdb" -> "1318829", "imdb" -> "tt36112899"))
    val decision = services.identity.measures.ResolverDecision(Seq(listing.key), None, 0.4, services.identity.measures.ResolverDecision.Basis.BelowThreshold, Nil)()
    var takes    = 0
    val (taken, read) = rounds[HeldAnswers.Key[?], Option[services.identity.measures.ResolverDecision]] {
      case CatalogueKeys.Linked(`page`)                             => Answer.Known(Seq(fantasy))
      case CatalogueKeys.Mapped(`fantasy`)                          => Answer.Known(Seq(services.identity.vocabulary.CatalogueHit(Some("Q135441923"), Some(1318829), Some("tt36112899"), "Wikidata P1265")))
      case FamilyKeys.Record(VoterFamily.Wiki, "Q135441923")        => Answer.Known(Some(item))
      case FamilyKeys.Fresh(VoterFamily.Wiki, "record|Q135441923") => true
      case HeldLookups.HasPage(Dependency.Via.Venues, `listing`)   => false
      case HeldAnswers.Found("tt36112899")                          => Answer.Known(Some(1318829))
    } { held =>
      takes += 1
      held.apart(new CatalogueTake(hasTmdb = false).catalogued(decision, Seq(listing), Set(VoterFamily.Wiki), _, mutable.Set.empty)).decided
    }
    taken.map(_.film) shouldBe Some(Some(1318829))
    read shouldBe Seq(CatalogueKeys.Linked(page), CatalogueKeys.Mapped(fantasy), FamilyKeys.Record(VoterFamily.Wiki, "Q135441923"),
      FamilyKeys.Fresh(VoterFamily.Wiki, "record|Q135441923"), HeldLookups.HasPage(Dependency.Via.Venues, listing), HeldAnswers.Found("tt36112899"))
    takes shouldBe 1   // six rounds of the catalogue's own, none of its take
  }
}
