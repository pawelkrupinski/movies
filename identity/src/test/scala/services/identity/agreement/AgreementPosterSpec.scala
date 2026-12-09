package services.identity.agreement

import services.identity.ModelResolution
import HeldFamilyAnswers.silent
import services.identity.{FilmTable, IdentityCalibration}
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, PosterAnswers, PosterHash, PosterQuestion, Question, VoterFamily}
import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

/** The venue posters on the agreement's way to the projection: a cluster nothing took takes the one candidate its poster
 *  matches, a film the families agree on is not taken when the poster matches another candidate, and a poster not
 *  hashed yet holds the cluster as the model left it and is asked for. */
class AgreementPosterSpec extends AnyFlatSpec with Matchers {
  /** The stage over `families` and `venuePages` on the pinned clock, the resolver's calibration and this spec's normalizer. */
  private def stageFixture(families: Map[VoterFamily, FamilyAnswers], venuePages: services.identity.IdentityLookups, stored: AgreementVerdicts,
                      tmdbOf: String => Answer[Option[Int]],
                      ask: Set[Question] => Unit = _ => (),
                      metrics: AgreementStage.Metrics = AgreementStage.Metrics.Silent,
                      changes: AnswerChanges = AnswerChanges.Unknown,
                      posters: PosterAnswers,
                      tmdb: Option[services.identity.IdentityLookups],
                      correctionPostersAtOnce: Int = AgreementStage.CorrectionPostersAtOnce,
                      attempted: Question => Boolean = _ => false): AgreementStage =
    AgreementStageFixture(families, venuePages, normalizer, IdentityCalibration.resolver, tmdbOf = tmdbOf, stored,
      clock = _root_.tools.SpecClock.Pinned, ask = ask, metrics = metrics, changes = changes, posters = posters, tmdb = tmdb, correctionPostersAtOnce = correctionPostersAtOnce, attempted = attempted)

  private val normalizer = SingleCountryNormalizer.titleNormalizer

  private val venuePoster = "https://kino.example/lalka.jpg"
  private val shown       = PosterHash(0x5a5a5a5a5a5aL)
  private def near(bits: Int) = PosterHash(shown.bits ^ ((1L << bits) - 1))

  /** TMDB's two "Lalka"s, and the venue's poster of the 2026 one. */
  private val table = new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 120), FilmTable.F(1002, "Lalka", 1968, "Wojciech Has", 159)), normalizer)
  private def lalka(title: String = "Lalka", poster: Option[String] = Some(venuePoster)): Listing =
    FilmTable.listing(Multikino, title).copy(poster = poster)

  private def resolutionOf(listing: Listing) = ModelResolution.of(ResolverDecision(Seq(listing.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)())

  private def stage(posters: PosterAnswers, families: Map[VoterFamily, FamilyAnswers] = silent, ask: Set[Question] => Unit = _ => ()) =
    stageFixture(families, table, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), ask = ask, posters = posters, tmdb = Some(table))

  "an unmatched cluster's venue poster" should "take the one candidate it matches, no other as near" in {
    val listing = lalka()
    val decided = stage(new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(PosterHash(0L), near(3)), 1002 -> Seq(PosterHash(-1L)))))
      .apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head
    (decided.film, decided.basis) shouldBe ((Some(1001), ResolverDecision.Basis.Poster))
    decided.explanation.last should include ("matches 'Lalka' (2026) (3 bits)")
  }

  // the no-drift principle (docs/design/identity-no-drift.md): a cluster's candidates are a cache of the TMDB searches
  // they were read from, so a search filed again with a film it did not find before reads them again: a film that
  // appears later is the candidate it would have been from the start
  it should "take a candidate a search filed again finds, as a stage reading it from the start does" in {
    val only1968 = new FilmTable(Seq(FilmTable.F(1002, "Lalka", 1968, "Wojciech Has", 159)), normalizer)
    var now: FilmTable = only1968
    val filed  = scala.collection.mutable.Set.empty[String]
    val asked  = scala.collection.mutable.Set.empty[services.identity.vocabulary.CandidateQuery]
    val lookups = new services.identity.IdentityLookups {
      def hasDetail(l: Listing): Boolean = now.hasDetail(l)
      def detail(l: Listing) = now.detail(l)
      def candidates(q: services.identity.vocabulary.CandidateQuery) = { asked += q; now.candidates(q) }
      def film(id: Int) = now.film(id)
    }
    val posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L))))
    def stageOver() = stageFixture(silent, lookups, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), posters = posters, tmdb = Some(lookups), changes = _ => Some(filed.toSet))
    val listing = lalka()
    val running = stageOver()
    running.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe None
    now = table
    // each search the stage read filed by its own id, as the family store files a search's documents
    val searches = asked.toSet.map(services.identity.vocabulary.Dependency.searchId)
    searches should not be empty
    filed ++= searches
    all(searches.map(running.reads)) shouldBe true
    val whole = stageOver().apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 2).decisions.head
    (whole.film, whole.basis) shouldBe ((Some(1001), ResolverDecision.Basis.Poster))
    running.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 2).decisions.head.film shouldBe whole.film
  }

  it should "take none when two candidates' posters are as near, or none is near enough" in {
    val listing = lalka()
    def decidedWith(films: Map[Int, Seq[PosterHash]]) =
      stage(new HeldPosters(Map(venuePoster -> Some(shown)), films)).apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head.film
    decidedWith(Map(1001 -> Seq(near(2)), 1002 -> Seq(near(4)))) shouldBe None
    decidedWith(Map(1001 -> Seq(near(6)), 1002 -> Seq(PosterHash(-1L)))) shouldBe None
  }

  it should "speak for no film of a stage relay's listing, nor where the venue shows none" in {
    val relay = FilmTable.listing(KinoMuza, "The Royal Ballet: The Nutcracker").copy(poster = Some(venuePoster))
    val nutcracker = new FilmTable(Seq(FilmTable.F(2001, "The Royal Ballet: The Nutcracker", 2024, "", 0)), normalizer)
    val relayStage = stageFixture(silent, nutcracker, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(2001 -> Seq(shown))), tmdb = Some(nutcracker))
    relayStage.apply(resolutionOf(relay), Map(relay.key -> relay).get, version = 1).decisions.head.film shouldBe None
    val bare = lalka(poster = None)
    stage(new HeldPosters(Map.empty, Map(1001 -> Seq(shown)))).apply(resolutionOf(bare), Map(bare.key -> bare).get, version = 1).decisions.head.film shouldBe None
  }

  it should "compare the poster against the cluster's candidates once TMDB answers the search it had not, never against none" in {
    var answered = false
    val searching = new services.identity.IdentityLookups {
      def hasDetail(listing: Listing): Boolean = false
      def detail(listing: Listing) = Answer.Known(None)
      def candidates(query: services.identity.vocabulary.CandidateQuery) = if (answered) table.candidates(query) else Answer.Unknown
      def film(tmdbId: Int) = table.film(tmdbId)
    }
    val listing = lalka()
    val voting = stageFixture(silent, searching, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), tmdb = Some(searching), posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L)))))
    voting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe None
    answered = true
    voting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 2).decisions.head.film shouldBe Some(1001)
  }

  it should "read a poster the venue re-cut, though the model hands over the same decision" in {
    val recut  = "https://kino.example/lalka-recut.jpg"
    val (was, now) = (lalka(), lalka().copy(poster = Some(recut)))
    val voting = stage(new HeldPosters(Map(venuePoster -> Some(PosterHash(-1L)), recut -> Some(shown)),
      Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(0L)))))
    val model  = resolutionOf(was)   // one decision object: the listings are equal, the poster outside their equality
    voting.apply(model, Map(was.key -> was).get, version = 1).decisions.head.film shouldBe None
    voting.apply(model, Map(now.key -> now).get, version = 1, republished = Some(Seq(now.key))).decisions.head.film shouldBe Some(1001)
  }

  it should "read every cluster's listings again when the caller cannot tell what was re-published" in {
    val recut  = "https://kino.example/lalka-recut.jpg"
    val (was, now) = (lalka(), lalka().copy(poster = Some(recut)))
    val voting = stage(new HeldPosters(Map(venuePoster -> Some(PosterHash(-1L)), recut -> Some(shown)),
      Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(0L)))))
    val model  = resolutionOf(was)
    voting.apply(model, Map(was.key -> was).get, version = 1).decisions.head.film shouldBe None
    voting.apply(model, Map(now.key -> now).get, version = 1, republished = None).decisions.head.film shouldBe Some(1001)
  }

  it should "ask a search TMDB had no answer to again only once something was filed, not on every pass" in {
    // the stage's TMDB lookups fall back to live TMDB: a blind read kept nowhere was a live search per pass per cluster
    var searches = 0
    val blind = new services.identity.IdentityLookups {
      def hasDetail(listing: Listing): Boolean = false
      def detail(listing: Listing) = Answer.Known(None)
      def candidates(query: services.identity.vocabulary.CandidateQuery) = { searches += 1; Answer.Unknown }
      def film(tmdbId: Int) = table.film(tmdbId)
    }
    val listing = lalka()
    val voting = stageFixture(silent, blind, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), tmdb = Some(blind), posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L)))))
    voting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1)
    val once = searches
    once should be > 0
    voting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1)   // a new decision, nothing filed
    searches shouldBe once
    voting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 2)
    searches should be > once
  }

  it should "hold the cluster while a poster is not hashed yet, and hand the poster to the queue" in {
    val listing = lalka()
    val handed  = scala.collection.mutable.ArrayBuffer.empty[Set[Question]]
    val waiting = stage(new HeldPosters(Map.empty, Map.empty), ask = handed += _)
    waiting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe None
    waiting.wanted.collect { case Question.Poster(q) => q } shouldBe Set(PosterQuestion.Venue(venuePoster))
    val films = stage(new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(shown))), ask = handed += _)
    films.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe None
    films.wanted.collect { case Question.Poster(q) => q } shouldBe Set(PosterQuestion.Film(1002))
    handed.flatten.collect { case Question.Poster(q) => q }.toSet shouldBe Set(PosterQuestion.Venue(venuePoster), PosterQuestion.Film(1002))
  }

  // The model's input gate (fix 1) waits on a listing's own questions; its venue poster is one, a function of the listing
  // alone. Without it a new member joined its voted cluster with its poster unhashed, the vote waited on it and the model's
  // "no film" was served until the poster's filing restored the vote seconds later: prod's poster:vote flips of 11-07..11-10
  // (UK Cineworld Cardiff's "Hadoota" x14, ES Artesiete's "DUNE" x6, each a new listing's own poster asked inline)
  "a listing's own questions" should "name its venue poster while it is not hashed, and none once it is or it speaks for no film" in {
    def postersAsked(posters: PosterAnswers, listing: Listing) = stage(posters).questionsOf(listing).collect { case Question.Poster(q) => q }
    postersAsked(new HeldPosters(Map.empty, Map.empty), lalka()) shouldBe Set(PosterQuestion.Venue(venuePoster))
    postersAsked(new HeldPosters(Map(venuePoster -> None), Map.empty), lalka()) shouldBe empty   // read, nothing there
    postersAsked(new HeldPosters(Map.empty, Map.empty), lalka(poster = None)) shouldBe empty
    // a stage relay's poster speaks for no film (PosterEvidence.shows): never read, so never waited on
    val relay = FilmTable.listing(KinoMuza, "The Royal Ballet: The Nutcracker").copy(poster = Some(venuePoster))
    postersAsked(new HeldPosters(Map.empty, Map.empty), relay) shouldBe empty
  }

  // ...and, once its venue poster is hashed, the posters of the films its OWN searches find: the vote and veto compare
  // the venue's poster with each, and those searches are a function of the listing too. Without them the gate let a
  // listing in with a candidate's poster unhashed, the take waited on it and the model's "no film" was served until its
  // filing restored the film seconds later (prod 11-08..11-10: US "Parkway Drive: Home" x83, the agreed film's own
  // poster; UK "Touché" x5 on build 903b634, a rival's). Asked as the gate's other questions are: the filing is the event
  // the listing is taken in on; a failed hash counts as attempted and is retried on its backoff.
  it should "name the posters of the films its own searches find once its venue poster is hashed, and none once they are" in {
    def postersAsked(posters: PosterAnswers) = stage(posters).questionsOf(lalka()).collect { case Question.Poster(q) => q }
    val hashed = Map(venuePoster -> Some(shown))
    postersAsked(new HeldPosters(hashed, Map.empty)) shouldBe Set(PosterQuestion.Film(1001), PosterQuestion.Film(1002))
    postersAsked(new HeldPosters(hashed, Map(1001 -> Seq(near(3))))) shouldBe Set(PosterQuestion.Film(1002))
    postersAsked(new HeldPosters(hashed, Map(1001 -> Seq(near(3)), 1002 -> Nil))) shouldBe empty
  }

  /** The families take Has's 1968 film; the venue's poster is the 2026 film's. */
  private val has = SourceRecord(Film("Lalka", None, Nil, Some(1968), Some(159), Some(Seq("Wojciech Has")), None, None), Map("tmdb" -> "1002"))
  private val agreeing: Map[VoterFamily, FamilyAnswers] =
    Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(family => family -> new HeldFamilyAnswers(family, Map("x" -> has))).toMap

  "a film the families agree on" should "not be taken when the venue's poster matches another candidate and not it" in {
    val listing = lalka()
    def decidedWith(films: Map[Int, Seq[PosterHash]]) =
      stage(new HeldPosters(Map(venuePoster -> Some(shown)), films), silent ++ agreeing)
        .apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head
    val vetoed = decidedWith(Map(1001 -> Seq(near(2)), 1002 -> Seq(PosterHash(-1L))))
    (vetoed.film, vetoed.basis) shouldBe ((Some(1001), ResolverDecision.Basis.Poster))   // vetoed, and the poster's own vote takes the 2026 film
    val passes = scala.collection.mutable.ArrayBuffer.empty[AgreementStage.Applied]
    stageFixture(silent ++ agreeing, table, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), metrics = passes += _, posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(2)), 1002 -> Seq(PosterHash(-1L)))), tmdb = Some(table))
      .apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1)
    (passes.last.posterVetoed, passes.last.takenPoster, passes.last.takenTmdb) shouldBe ((1, 1, 0))
    val agreed = decidedWith(Map(1001 -> Seq(PosterHash(0L)), 1002 -> Seq(PosterHash(-1L))))
    (agreed.film, agreed.basis) shouldBe ((Some(1002), ResolverDecision.Basis.Agreed))   // a poster matching no candidate vetoes nothing
  }

  // stage 4b (compute, then commit): a take returns what it changes as a value -- what it asks, its wait, a poster's veto --
  // and its caller applies it; deciding it changes neither the stage's waits nor the apply's pass
  it should "be decided as a value saying a poster vetoed it, changing nothing until its caller applies it" in {
    val listing = lalka()
    val s       = stage(new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(2)), 1002 -> Seq(PosterHash(-1L)))), silent ++ agreeing)
    val model   = resolutionOf(listing)
    s.apply(model, Map(listing.key -> listing).get, version = 1)
    val verdict = s.pipeline.heldVerdicts().next()
    val takes   = s.pipeline.takes
    takes.takeWaits(verdict.id) = StageWaits.ClusterWait(verdict.listings, Set(Question.Poster(PosterQuestion.Venue(venuePoster))))
    val took    = takes.verdictTake(model.decisions.head, AgreementEvidence.Cluster(verdict.id, Seq(listing), verdict.listings), Seq(listing),
      Some(verdict), _ => None)
    (took.decision.film, took.vetoed, took.waiting) shouldBe ((Some(1001), true, None))
    takes.takeWaits.keySet shouldBe Set(verdict.id)   // decided, not applied: the wait kept stands
    val pass    = new AgreementPass(version = 2, corrections = 0)
    takes.applied(verdict.id, took, pass) shouldBe took.decision
    (pass.posterVetoed, pass.asked.toSet, takes.takeWaits.keySet) shouldBe ((1, took.asked, Set.empty))
  }

  // The one settle rule (docs/design/identity-questions.md, step 4): a poster attempted and not hashed is no evidence —
  // the cluster decided without it, the poster asked still — and its hash, once filed, is read.
  it should "decide without a candidate's poster once its hashing was attempted, and read the hash once it is filed" in {
    val listing = lalka()
    val posters = new FilingPosters(shown, Map(1001 -> Seq(near(3))))
    var failed = false
    val voting = stageFixture(silent, table, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), posters = posters, tmdb = Some(table), attempted = { case Question.Poster(PosterQuestion.Film(1002)) => failed; case _ => false })
    def decided(version: Long) = voting.apply(resolutionOf(listing), Map(listing.key -> listing).get, version).decisions.head
    decided(1).film shouldBe None                                         // 1002's poster never hashed: held
    failed = true
    decided(1).film shouldBe Some(1001)                                   // its hashing failed: decided on 1001's alone
    voting.wanted should contain (Question.Poster(PosterQuestion.Film(1002)))
    posters.filed(1002, Seq(near(2)))                                     // hashed at last, as near: no poster speaks for one
    decided(2).film shouldBe None
  }
  // every take of an apply reads its posters through the apply's memo, as a correction does: a poster's document read and
  // decoded once an apply, however many clusters compare it (the unmatched path read the raw store, 1-3 times a take)
  "an apply" should "read each poster of the store once, however many clusters compare it" in {
    val (muza, multikino) = (FilmTable.listing(KinoMuza, "Lalka").copy(poster = Some(venuePoster)), lalka())
    val reads = scala.collection.mutable.ListBuffer.empty[String]
    val held  = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L))))
    val counting = new PosterAnswers {
      def venue(url: String) = { reads += s"venue $url"; held.venue(url) }
      def film(tmdbId: Int)  = { reads += s"film $tmdbId"; held.film(tmdbId) }
      override def unread(question: PosterQuestion) = { reads += s"unread $question"; held.unread(question) }
      override def fresh(question: PosterQuestion)  = { reads += s"fresh $question"; held.fresh(question) }
    }
    val two = ModelResolution.of(Seq(muza, multikino).map(l => ResolverDecision(Seq(l.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)())*)
    val decided = stage(counting).apply(two, Map(muza.key -> muza, multikino.key -> multikino).get, version = 1).decisions
    decided.map(_.film) shouldBe Seq(Some(1001), Some(1001))
    reads.groupBy(identity).collect { case (read, times) if times.size > 1 => read -> times.size } shouldBe empty
  }
  // a renewal of thousands at once (young films weekly, a cap raised: ~8.7k films over the five countries) leaves posters
  // to hash again, each read meanwhile and nothing waiting on them: asked a few at a time as the corrections' posters are
  it should "hand the posters it asks again a few at a time, as the corrections' posters" in {
    val listing = lalka()
    val films   = Seq(1001, 1002).map(PosterQuestion.Film(_))
    val renewing = stageFixture(silent, table, new InMemoryAgreementVerdicts, tmdbOf = _ => Answer.Known(None), tmdb = Some(table), correctionPostersAtOnce = 1, posters = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L))), stale = films.toSet), attempted = { case Question.Poster(_) => true; case _ => false })
    renewing.apply(resolutionOf(listing), Map(listing.key -> listing).get, version = 1).decisions.head.film shouldBe Some(1001)
    renewing.wanted.collect { case Question.Poster(poster) => poster } shouldBe Set(films.head)
  }
}
