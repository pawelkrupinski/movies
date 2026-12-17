package services.identity.agreement

import models.{ImdbId, TmdbId}
import scala.collection.mutable

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}
import tools.ThePoint.thePoint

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
    thePoint {
      outcome shouldBe ClusterVerdicts.Outcome(Some(found), ClusterVerdicts.Changes(asked = Set(gap), backfill = true))
      read shouldBe Seq(ReceiptKeys.Unreached)
    }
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
    thePoint {
      read shouldBe Seq(ResolveKeys.Verdict(VoterFamily.Filmweb), ResolveKeys.NewShape, InlineAsker.Asked(0, Set(gap)),
        HeldAnswers.AfterRound(ResolveKeys.Verdict(VoterFamily.Filmweb), 1), HeldAnswers.AfterRound(HeldAnswers.AllTried(Set(gap)), 1))
      outcome shouldBe ClusterVerdicts.Outcome(None, ClusterVerdicts.Changes(asked = Set(gap), resolves = 1,
        waiting = Some(Some(ClusterWait(42L, Set(gap))))))
    }
  }

  private def take(found: Option[StoredVerdict], freshLeft: Boolean) =
    CorrectionRounds.ModelTake("correction|7", 42L, found, None, "rules-now", freshLeft)

  private val standing = StoredCorrection(Some(TmdbId(550)), Some("switched"), waiting = false)
  private val found    = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-then", correction = Some(standing))

  "A model take's correction" should "stand as last decided once the budget of fresh reads is spent, reading nothing" in {
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = false), _ => fail("not read afresh")))
    thePoint {
      outcome shouldBe CorrectionRounds.Outcome(Some(standing), spendsFresh = true)
      read shouldBe empty
    }
  }

  it should "be read afresh while the budget lasts, the correction to store returned, the budget spent by its orchestrator" in {
    val afresh   = StoredCorrection(None, None, waiting = false)
    val first: CorrectionKeys.Read = Noted((afresh, None))
    val (outcome, read) = rounds[CorrectionKey[?], CorrectionRounds.Outcome](PartialFunction.empty)(
      CorrectionRounds.decided(_, take(Some(found), freshLeft = true), _ => first))
    thePoint {
      read shouldBe empty
      outcome shouldBe CorrectionRounds.Outcome(Some(afresh), spendsFresh = true, afresh = Some(CorrectionFiling(afresh, Map.empty, None)))
    }
  }

  it should "stand as stored, waiting, while its wait's gaps are untried: the gaps one key, read in one round" in {
    val waiting = StoredCorrection(Some(TmdbId(550)), Some("switched"), waiting = true)
    val found   = StoredVerdict("correction|7", 42L, Map.empty, None, rules = "rules-now", correction = Some(waiting))
    val gaps    = Set[Question](gap, Question.Family(VoterFamily.Imdb, "title|dyrygent"))
    val (outcome, read) = rounds[HeldAnswers.Key[?], CorrectionRounds.Outcome] {
      case HeldAnswers.AllTried(`gaps`) => false
      case CorrectionKeys.Clean         => true
    }(CorrectionRounds.decided(_, take(Some(found), freshLeft = true).copy(waiting = Some(ClusterWait(42L, gaps))), _ => fail("not read afresh")))
    thePoint {
      outcome shouldBe CorrectionRounds.Outcome(Some(waiting))
      // a key for the set, not one a question: every quiet tick asks it of each waiting take
      read shouldBe Seq(HeldAnswers.AllTried(gaps), CorrectionKeys.Clean)
    }
  }

  // DE mirror 2026-12-03 (AgreementSearchFilingCost): a quiet tick allocated 26 MB before the productions were read in
  // rounds, 92 MB after -- each title search and record its own round, every round parsing again every hit before it. The
  // productions are read first: the venues' pages, then every family's searches at once, then the records they name.
  private val works    = Seq("Aida", "Tosca", "Carmen", "Macbeth", "Otello", "Turandot", "Rigoletto", "Nabucco")
  private val houses   = Seq("The Metropolitan Opera", "Royal Opera House")
  private val families = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes, VoterFamily.Metacritic)
  private val produced: Map[VoterFamily, FamilyAnswers] = families.map(family => family -> new HeldFamilyAnswers(family,
    (for (house <- houses; work <- works) yield s"$house-$work" -> SourceRecord(
      services.identity.measures.Film(s"$house: $work", None, Nil, Some(2026), None, None, None, None))).toMap)).toMap
  private val queries = for (house <- houses; work <- works) yield s"$house: $work"

  /** The fill's house productions of a relay billing every production ([[FillAnswers.productions]]), read in the verdict's
   *  rounds: what it came to, and how many rounds it read. */
  private def productions(): (Answer[Seq[services.identity.measures.Film]], Int) = {
    var rounds   = 0
    val listings = queries.map(services.identity.FilmTable.listing(models.KinoMuza, _))
    val (found, _) = HeldAnswers.rounds[HeldAnswers.Key[?], Answer[Seq[services.identity.measures.Film]]] { keys =>
      rounds += 1
      keys.map {
        case key: FamilyKeys.FamilyKey[?] => key.readFrom(produced(key.family))
        case _: HeldLookups.Page          => Answer.Known(None)
        case other                        => fail(s"not read by the productions: $other")
      }
    }(held => new FillAnswers(held, mutable.Map.empty).productions(listings, families, mutable.Set.empty))
    (found, rounds)
  }

  "A cluster's house productions" should "be read first: the venues' pages, every family's searches, then the records they name" in {
    val (found, rounds) = productions()
    thePoint {
      found.answered.getOrElse(Nil).map(_.title).distinct.sorted shouldBe queries.sorted
      rounds shouldBe 3
    }
  }

  // DE mirror 2026-12-04: each hit's title parsed for a house's banner once a search finding it, +2 MB a quiet tick
  it should "parse each hit's title once, however many families' searches find it" in {
    val parsed = mutable.ArrayBuffer.empty[String]
    val found  = AgreementCandidates.productionsIn(queries, families,
      [A] => (keys: Seq[FamilyKeys.FamilyKey[A]]) => keys.map(key => key.readFrom(produced(key.family))), mutable.Set.empty, None,
      title => { parsed += title; Broadcast.billsAProduction(title) })
    thePoint {
      found.films.map(_.title).distinct.sorted shouldBe queries.sorted
      parsed.sorted shouldBe queries.sorted
    }
  }

  // stage 4b's fold of the inline ask into the correction's own rounds: before, the ask read the whole correction again
  // of its source -- TMDB's records, the posters, the candidates -- though an ask asks only the families
  "A model take's correction met in a new shape" should "ask inline in its own rounds, reading again after each only what an ask can change" in {
    val record  = HeldLookups.Record(Dependency.Via.Tmdb, TmdbId(550))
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
    thePoint {
      outcome shouldBe CorrectionRounds.Outcome(Some(waiting), afresh = Some(CorrectionFiling(waiting, Map.empty, Some(ClusterWait(42L, Set(gap))))))
    }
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
    def film(id: TmdbId) = services.identity.vocabulary.PosterQuestion.Film(id)
    def posterKeys(question: services.identity.vocabulary.PosterQuestion, answer: PosterKeys.PosterKey[?]) =
      Seq(answer, PosterKeys.Fresh(question), HeldAnswers.Attempted(Question.Poster(question)))
    val records    = Seq(1001, 1002).map(id => HeldLookups.Record(Dependency.Via.Tmdb, TmdbId(id)))
    val ((distances, asked), read) = rounds[HeldAnswers.Key[?], (Answer[Seq[Map[TmdbId, Option[Int]]]], Set[Question])] {
      case PosterKeys.Venue(`url`)                    => Answer.Known(Some(shown))
      case PosterKeys.Film(id)                        => Answer.Known(Seq(if (id == TmdbId(1001)) shown else far))
      case PosterKeys.Fresh(_)                        => true
      case HeldAnswers.Attempted(_)                   => false
      case CorrectionKeySource.Candidates(`cluster`)  => ClusterCandidates.CandidateFilms(42L, Seq(TmdbId(1001), TmdbId(1002)), None, Map.empty)
      case HeldLookups.Record(Dependency.Via.Tmdb, _) => Answer.Known(None)
    }(held => PosterReading.distancesOver(held, AgreementEvidence.Tmdb.Present, Seq(listing), also = None)(held(CorrectionKeySource.Candidates(cluster)).films))
    thePoint {
      read shouldBe posterKeys(venue, PosterKeys.Venue(url)) ++ Seq(CorrectionKeySource.Candidates(cluster)) ++ records ++
        posterKeys(film(TmdbId(1001)), PosterKeys.Film(TmdbId(1001))) ++ posterKeys(film(TmdbId(1002)), PosterKeys.Film(TmdbId(1002)))
      asked shouldBe empty
      distances shouldBe Answer.Known(Seq(Map(TmdbId(1001) -> Some(0), TmdbId(1002) -> Some(shown.distance(far)))))
    }
  }

  // stage 4b step 10: a take is decided in rounds over its keys -- TMDB's find of the fill's (or the agreed film's) IMDb
  // id and the record the poster vote names among them -- before, read live through the stage's evidence and its tracked
  // lookups, outside any round
  private val find = Question.Find(ImdbId("tt0062982"))

  "A take's agreed or filled film" should "read TMDB's find of its IMDb id as a key, then the question memory's say while it is not answered" in {
    val ((film, finding), read) = rounds[HeldAnswers.Key[?], (Answer[Option[TmdbId]], Set[Question])] {
      case HeldAnswers.Found(_) => Answer.Unknown
      case HeldAnswers.Attempted(`find`)  => true
    } { held =>
      val finding = mutable.Set.empty[Question]
      (AgreementEvidence.filmNamed(held)(None, Some(ImdbId("tt0062982")), finding), finding.toSet)
    }
    thePoint {
      read shouldBe Seq(HeldAnswers.Found(ImdbId("tt0062982")), HeldAnswers.Attempted(find))
      (film, finding) shouldBe ((Answer.Failed, Set(find)))   // attempted and not answered: decided on as naming none
    }
  }

  it should "read nothing where its record names its TMDB id" in {
    val (film, read) = rounds[HeldAnswers.Key[?], Answer[Option[TmdbId]]](PartialFunction.empty)(
      AgreementEvidence.filmNamed(_)(Some(TmdbId(1002)), Some(ImdbId("tt0062982")), mutable.Set.empty))
    thePoint {
      (film, read) shouldBe ((Answer.Known(Some(1002)), Nil))
    }
  }

  "A take's poster vote" should "name the film it takes by TMDB's record as a key of its take's rounds" in {
    val record   = HeldLookups.Record(Dependency.Via.Tmdb, TmdbId(1001))
    val lalka    = services.identity.measures.Film("Lalka", None, Nil, Some(2026), None, None, None, None)
    val decision = services.identity.measures.ResolverDecision(Nil, None, 0.5, services.identity.measures.ResolverDecision.Basis.BelowThreshold, Nil)()
    val distances: Answer[Seq[Map[TmdbId, Option[Int]]]] = Answer.Known(Seq(Map(TmdbId(1001) -> Some(2), TmdbId(1002) -> Some(40))))
    val (voted, read) = rounds[HeldAnswers.Key[?], Option[services.identity.measures.ResolverDecision]] {
      case `record` => Answer.Known(Some(lalka))
    }(new PosterVoteTake(AgreementEvidence.Tmdb.Present).voted(decision, distances, _))
    thePoint {
      read shouldBe Seq(record)
      voted.map(v => (v.film, v.explanation.last)) shouldBe
        Some((Some(1001), "the venue's poster matches 'Lalka' (2026) (2 bits), no other candidate's within " + services.identity.measures.PosterEvidence.VoteBits))
    }
  }
}
