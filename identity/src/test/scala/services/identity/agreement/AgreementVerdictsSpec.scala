package services.identity.agreement

import services.identity.NoFilmLookups
import models.{ImdbId, TmdbId}
import models.ListingKey
import services.identity.measures.{Film, ResolverDecision}
import services.identity.vocabulary.{Dependency, PosterQuestion, Question, VoterFamily}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** A stored agreement verdict reads back as it was kept — the answers it read and the film agreed on, or none. */
class AgreementVerdictsSpec extends AnyFlatSpec with Matchers with org.scalatest.LoneElement {
  private def read(id: String): Dependency = Dependency.parse(id)

  "the verdict index" should "read the stored verdicts once, when the stage's builder loads it: before any apply decides or a filing asks what they read" in {
    // docs/design/resolver-answer-snapshot.md, stage 4: the stored verdicts are the stage's read round, never read from
    // inside the first decision (or filing's reader) to touch one
    val held    = new InMemoryAgreementVerdicts
    val verdict = StoredVerdict("k", 42L, Map(read("tmdb|title|Klondike") -> 7L), None)
    held.replace(Set.empty, Seq(verdict))
    var reads   = 0
    val counted = new AgreementVerdicts {
      def all(): Seq[StoredVerdict] = { reads += 1; held.all() }
      def replace(removed: Set[String], added: Seq[StoredVerdict]): Unit = held.replace(removed, added)
    }
    val index = new VerdictIndex(new AgreementSources.VerdictSource { val stored = counted; val changes = AnswerChanges.Unknown })
    reads shouldBe 0 // building the index reads nothing (CLAUDE.md, "No IO at construction"): the stage's builder loads it
    index.load()
    thePoint {
      reads shouldBe 1
      index.get("k") shouldBe Some(verdict)
      index.byListings(42L, services.identity.agreement.VerdictIndex.Verdicts.Takes) shouldBe Some(verdict)
      index.size shouldBe 1
      reads shouldBe 1
    }
  }

  "an apply's stored verdicts" should "remove those it no longer reads and keep those it moved, a backfill decided again to a wait dropped" in {
    val pass  = new AgreementPass(1L, 1)
    val kept  = StoredVerdict("a", 1L, Map.empty, None, rules = "now")
    val again = StoredVerdict("b", 2L, Map.empty, None, rules = "then")
    pass.seen ++= Seq("a", "b"); pass.moved ++= Seq(kept, again); pass.backfilled += "b"
    AgreementPipeline.storedOf(pass, held = Set("a", "b", "gone"), decidedUnder = "now") shouldBe Some((Set("b", "gone"), Seq(kept)))
    val quiet = new AgreementPass(2L, 1)
    quiet.seen += "a"
    thePoint {
      AgreementPipeline.storedOf(quiet, held = Set("a"), decidedUnder = "now") shouldBe None
    }
  }

  "an inline ask's rounds" should "ask while questions are left, rounds remain and their time is not spent" in {
    val first = InlineAsker.Rounds("read 0", Set(Question.Find(ImdbId("tt1"))))
    first.due(elapsed = 1000L).map(_.toMillis) shouldBe Some(AgreementStage.AskNowWithin.toMillis - 1000L)
    first.due(elapsed = AgreementStage.AskNowWithin.toMillis) shouldBe None
    val next = first.read("read 1", (_, asked) => Set(Question.Find(ImdbId("tt2"))) -- asked)
    thePoint {
      next shouldBe InlineAsker.Rounds("read 1", Set(Question.Find(ImdbId("tt2"))), Set(Question.Find(ImdbId("tt1"))), 1)
      next.read("read 2", (_, _) => Set.empty).due(1000L) shouldBe None
      Iterator.iterate(first)(_.read("again", (_, _) => Set(Question.Find(ImdbId("tt3"))))).drop(AgreementStage.InlineRounds).next().due(1000L) shouldBe None
    }
  }

  "a stored verdict" should "read back with its reads and its agreed film's families, leaning families, ids, cross-ids, title and year" in {
    val film    = Film("Klondike", None, Nil, Some(2022), None, None, None, None)
    val agreed  = StoredVerdict("k", 42L, Map(read("imdb|title|Klondike") -> 7L, read("rt|record|klondike_2022") -> -3L),
      Some(AgreedFilm(Set(VoterFamily.Imdb, VoterFamily.RottenTomatoes, VoterFamily.Metacritic), SourceRecord(film, Map("imdb" -> "tt16315948")),
        Map(VoterFamily.Imdb -> "tt16315948", VoterFamily.RottenTomatoes -> "klondike_2022", VoterFamily.Metacritic -> "klondike"))))
    AgreementVerdicts.decode(AgreementVerdicts.encode(agreed)) shouldBe agreed
    val leaned = agreed.copy(agreed = agreed.agreed.map(_.copy(families = Set(VoterFamily.Imdb, VoterFamily.RottenTomatoes), leaning = Set(VoterFamily.Wiki), corroborated = Set(Agreement.ListingFacts))))
    AgreementVerdicts.decode(AgreementVerdicts.encode(leaned)) shouldBe leaned
    val none = StoredVerdict("k", 42L, Map(read("imdb|title|Klondike") -> 7L), None)
    AgreementVerdicts.decode(AgreementVerdicts.encode(none)) shouldBe none
    val filled = none.copy(filled = Some(StoredFill("venues.current", None, Some(ImdbId("tt46658626")), "filled by venues.current: …")))
    AgreementVerdicts.decode(AgreementVerdicts.encode(filled)) shouldBe filled
    val refused = none.copy(refused = Some("no agreement on 'When Pigs Fly' (1993): the venue runs it 80′, more than 10′ short of its 94′"))
    thePoint {
      AgreementVerdicts.decode(AgreementVerdicts.encode(refused)) shouldBe refused
    }
  }

  it should "read back its agreed film's every fact, which the take reads again after a restart" in {
    // DE "Internationales Gitarrenfestival Tübingen - Eröffnungskonzert - Raíces": the families agree on 'Roots' (1954), whose
    // ORIGINAL title is the billing's last piece. Kept as its title and year alone, the restarted stage no longer saw the
    // piece and took the film the whole resolve refuses (identity-slice --drift, recording 573)
    val film = services.identity.IdentityAnswerBsonSpec.roots
    val agreed = StoredVerdict("r", 7L, Map(read("imdb|title|Raíces") -> 1L),
      Some(AgreedFilm(Set(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb), SourceRecord(film, Map("imdb" -> "tt0047395", "tmdb" -> "122769")),
        Map(VoterFamily.Imdb -> "tt0047395", VoterFamily.Wiki -> "Q7366720", VoterFamily.Filmweb -> "100"))))
    AgreementVerdicts.decode(AgreementVerdicts.encode(agreed)) shouldBe agreed
  }

  it should "keep its agreed film in the one format every store writes a film in" in {
    val film   = services.identity.IdentityAnswerBsonSpec.roots
    val agreed = StoredVerdict("r", 7L, Map.empty, Some(AgreedFilm(Set(VoterFamily.Imdb), SourceRecord(film, Map("imdb" -> "tt0047395")),
      Map(VoterFamily.Imdb -> "tt0047395"))))
    AgreementVerdicts.encode(agreed).getDocument("agreed").getDocument("film") shouldBe services.identity.IdentityAnswerBson.film(Some(film))
  }

  // FilmBson, the agreed films' own format until 2026-11-21, parsed its day unguarded: one stored day that did not parse
  // threw out the read of every verdict
  it should "read an agreed film whose day does not parse, the day as none" in {
    val film   = services.identity.IdentityAnswerBson.film(Some(services.identity.IdentityAnswerBsonSpec.roots)).asDocument.clone()
      .append("released", org.bson.BsonString("1955-02-30"))
    val stored = AgreementVerdicts.encode(StoredVerdict("r", 7L, Map.empty, Some(AgreedFilm(Set(VoterFamily.Imdb),
      SourceRecord(Film("x"), Map("imdb" -> "tt0047395")), Map(VoterFamily.Imdb -> "tt0047395")))))
    stored.getDocument("agreed").put("film", film)
    AgreementVerdicts.decode(stored).agreed.map(_.record.film) shouldBe Some(services.identity.IdentityAnswerBsonSpec.roots.copy(released = None))
  }

  // HardClusterConvergenceIntegrationSpec on land-all (2026-10-25): a receipt naming a TMDB search by its query's sort
  // key ("a\u0000Pat Garrett & Billy the Kid") was no field name Mongo writes — a NUL ends a BSON cstring
  it should "write to Mongo with a receipt naming TMDB's searches, and read them again" in {
    val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer
    val tour = new SeventeenTour; import tour.{byKey, families, model}
    val stored = new InMemoryAgreementVerdicts
    AgreementStageFixture(families, NoFilmLookups, normalizer, services.identity.IdentityCalibration.resolver, tmdbOf = _ => services.identity.vocabulary.Answer.Known(None),
      stored, clock = _root_.tools.SpecClock.Pinned, tmdb = Some(NoFilmLookups),
      rules = services.identity.agreement.UnifiedRules("t", services.identity.agreement.UnifiedEvidence.Guards, Seq("venues.current")))
      .apply(model, byKey.get, version = 1)
    val verdict = stored.all().loneElement
    verdict.reads.keys.exists { case Dependency.Lookup(Dependency.Via.Tmdb, _, Question.Candidate(_)) => true; case _ => false } shouldBe true
    // as the driver writes it: every field name a BSON cstring
    val written = new org.bson.RawBsonDocument(AgreementVerdicts.encode(verdict), new org.bson.codecs.BsonDocumentCodec())
    thePoint {
      AgreementVerdicts.decode(written.toBsonDocument) shouldBe verdict
    }
  }

  "a stored correction of a model take" should "read back with its film, its line, its receipt and whether it waits" in {
    val reads     = Map(read("imdb|title|Klondike") -> 7L, Dependency.Asked(Question.Find(ImdbId("tt1"))) -> 0L,
      Dependency.Asked(Question.Poster(PosterQuestion.Venue("https://v/p.jpg"))) -> 0L)
    val corrected = StoredVerdict(AgreementStage.correctionId("k"), 42L, reads, None, "r",
      correction = Some(StoredCorrection(Some(TmdbId(30497)), Some("corrected from … by families and poster"), waiting = false)))
    AgreementVerdicts.decode(AgreementVerdicts.encode(corrected)) shouldBe corrected
    val standing  = corrected.copy(correction = Some(StoredCorrection(None, None, waiting = true)))
    thePoint {
      AgreementVerdicts.decode(AgreementVerdicts.encode(standing)) shouldBe standing
    }
  }

  // The NUL receipt passed every unit spec because the in-memory store kept the verdict it was handed: it writes as Mongo
  // does. A receipt names its dependencies as values now, never field names: one naming a NUL writes and reads back.
  "the in-memory verdicts" should "write a receipt naming a NUL, and read it back" in {
    val nul = StoredVerdict("k", 42L, Map(Dependency.Unparsed("venues|detail|a\u0000Pat Garrett & Billy the Kid") -> 7L), None)
    val kept = new InMemoryAgreementVerdicts()
    kept.replace(Set.empty, Seq(nul))
    kept.all() shouldBe Seq(nul)
  }

  "a receipt" should "name every dependency by the one codec, and read each back as it was" in {
    val key = models.ListingKey.Published("Kino Muza", "Lalka | x", Some(2025), Seq("Maciej Kawalski"))
    val every = Seq[Dependency](
      Dependency.Answer(Question.Family(VoterFamily.Filmweb, "title|Lalka")),
      Dependency.Answer(Question.Family(VoterFamily.RottenTomatoes, "record|lalka|x")),
      Dependency.Attempted(Question.Record(TmdbId(913760))),
      Dependency.Asked(Question.Find(ImdbId("tt0064570"))),
      Dependency.Asked(Question.Catalogue(services.identity.vocabulary.CatalogueQuestion.Page("https://a/b|c"))),
      Dependency.Lookup(Dependency.Via.Venues, Dependency.Aspect.Answer, Question.VenuePage(key)),
      Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(services.identity.vocabulary.CandidateQuery.Title("Pat Garrett & Billy the Kid"))),
      Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Release, Question.FilmRecord(TmdbId(7))),
      Dependency.Lookup(Dependency.Via.Venues, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(7))),
      Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Cast, Question.FilmRecord(TmdbId(7))),
      Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Overview, Question.FilmRecord(TmdbId(7))),
      Dependency.Year)
    every.foreach(dependency => Dependency.parse(Dependency.encode(dependency)) shouldBe dependency)
    every.map(Dependency.encode).distinct should have size every.size.toLong
    val receipt = every.zipWithIndex.map { case (dependency, i) => dependency -> i.toLong }.toMap
    val written = new org.bson.RawBsonDocument(new org.bson.BsonDocument("reads", AgreementVerdicts.receiptOf(receipt)), new org.bson.codecs.BsonDocumentCodec())
    thePoint {
      AgreementVerdicts.receipt(written.toBsonDocument.get("reads")) shouldBe receipt
    }
  }

  it should "read one stored before it was typed, its field names the dependencies' ids, an id it no longer names never standing" in {
    val legacy = new org.bson.BsonDocument("imdb|title|Klondike", org.bson.BsonInt64(7L)).append("clock", org.bson.BsonInt64(1L))
      .append("tmdb|film|9", org.bson.BsonInt64(2L)).append("venues|detail|0", org.bson.BsonInt64(3L))
    AgreementVerdicts.receipt(legacy) shouldBe Map(read("imdb|title|Klondike") -> 7L, Dependency.Year -> 1L,
      Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(9))) -> 2L, Dependency.Unparsed("venues|detail|0") -> 3L)
  }

  "a dependency's filing" should "be the id its answer is filed under on the answers' changes" in {
    read("imdb|title|Klondike").filing shouldBe "imdb|title|Klondike"
    Dependency.Lookup(Dependency.Via.Venues, Dependency.Aspect.Cast, Question.FilmRecord(TmdbId(7))).filing shouldBe AgreementStage.recordReadId(TmdbId(7))
    Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(services.identity.vocabulary.CandidateQuery.Title("x"))).filing shouldBe
      Dependency.searchId(services.identity.vocabulary.CandidateQuery.Title("x"))
    // whichever lookups read it: one search, one filing
    Dependency.Lookup(Dependency.Via.Venues, Dependency.Aspect.Answer, Question.Candidate(services.identity.vocabulary.CandidateQuery.Title("x"))).filing shouldBe
      "tmdb|candidates|t:x"
    Dependency.Asked(Question.Find(ImdbId("tt1"))).filing shouldBe Question.Find(ImdbId("tt1")).id.get
  }

  it should "read an agreed film stored before its facts were kept: the title and the year alone" in {
    val agreed = StoredVerdict("old", 5L, Map.empty, Some(AgreedFilm(Set(VoterFamily.Imdb), SourceRecord(Film("Klondike", year = Some(2022)), Map("imdb" -> "tt16315948")),
      Map(VoterFamily.Imdb -> "tt16315948"))))
    val stored = AgreementVerdicts.encode(agreed)
    stored.getDocument("agreed").remove("film")
    AgreementVerdicts.decode(stored) shouldBe agreed
  }

  "a receipt of no stored reads" should "be none, whatever stands in its place" in {
    AgreementVerdicts.receipt(org.bson.BsonNull.VALUE) shouldBe Map.empty
  }

  "what a take's stored correction stands on" should "move with a listing's poster and days, and read a listing nobody holds as having none" in {
    val (held, absent) = (ListingKey.Published("Kino A", "Klondike", None, Nil), ListingKey.Published("Kino B", "Klondike", None, Nil))
    val decision = ResolverDecision(Seq(held, absent), Some(TmdbId(1)), 1.0, ResolverDecision.Basis.OwnMatch, Nil)()
    val cinema   = models.Cinema.all.head
    def listing(poster: Option[String]) = services.identity.measures.Listing(cinema, held, "Klondike", "Klondike", "Klondike", None, Nil, None, None, None, poster = poster)
    def digest(poster: Option[String]) = StoredCorrection.digestOf(decision, key => Some(listing(poster)).filter(_.key == key))
    digest(Some("https://p/1.jpg")) should not be digest(Some("https://p/2.jpg"))
    digest(None) shouldBe digest(None)
    StoredCorrection.digestOf(decision, _ => None) should not be digest(None)
  }
}
